import argparse
import csv
import json
import os
import sys
import time
import urllib.parse
import urllib.request

BASE_URL = "https://api.openalex.org"
SELECT_FIELDS = "id,display_name,publication_year,publication_date,type,cited_by_count,open_access,doi"

class HttpError(Exception):
    pass

def ensure_dir(path):
    if not os.path.isdir(path):
        os.makedirs(path, exist_ok=True)

def build_url(path, params):
    return f"{BASE_URL}/{path}?{urllib.parse.urlencode(params, doseq=True)}"

def fetch_json(url, headers, max_retries=5):
    wait = 1.0
    for _ in range(max_retries):
        req = urllib.request.Request(url, headers=headers)
        try:
            with urllib.request.urlopen(req, timeout=60) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            if e.code == 429:
                ra = e.headers.get("Retry-After")
                sleep_for = float(ra) if ra else wait
                time.sleep(sleep_for)
                wait = min(wait * 2, 60)
                continue
            if 500 <= e.code < 600:
                time.sleep(wait)
                wait = min(wait * 2, 60)
                continue
            body = None
            try:
                body = e.read().decode("utf-8", "ignore")
            except Exception:
                body = None
            msg = f"HTTP {e.code}: {e.reason}"
            if body:
                msg = f"{msg} | {body[:500]}"
            raise HttpError(msg)
        except urllib.error.URLError:
            time.sleep(wait)
            wait = min(wait * 2, 60)
            continue
    raise HttpError("Failed after retries")

def infer_fields(select):
    return [s.strip() for s in select.split(",") if s.strip()]

def normalize_row(row, fields):
    out = {}
    for f in fields:
        v = row.get(f)
        if isinstance(v, (dict, list)):
            out[f] = json.dumps(v, ensure_ascii=False)
        else:
            out[f] = v
    return out

def write_csv(path, rows, fields, append):
    mode = "a" if append else "w"
    with open(path, mode, newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=fields, extrasaction="ignore")
        if not append:
            w.writeheader()
        for r in rows:
            w.writerow(r)

def fetch_most_cited(n, select, email, api_key):
    fields = infer_fields(select)
    params = {"per-page": min(200, n), "select": select, "cursor": "*", "sort": "cited_by_count:desc"}
    if email:
        params["mailto"] = email
    if api_key:
        params["api_key"] = api_key
    headers = {"User-Agent": f"openalex-samples/1.0 (+{email})" if email else "openalex-samples/1.0", "Accept": "application/json"}
    total = 0
    out = []
    cursor = "*"
    while total < n:
        params["per-page"] = min(200, n - total)
        params["cursor"] = cursor
        url = build_url("works", params)
        data = fetch_json(url, headers)
        results = data.get("results", [])
        if not results:
            break
        rows = [normalize_row(r, fields) for r in results]
        out.extend(rows)
        total += len(rows)
        cursor = data.get("meta", {}).get("next_cursor")
        if not cursor:
            break
        time.sleep(0.15)
    return out[:n], fields

def fetch_random(n, select, email, api_key):
    fields = infer_fields(select)
    headers = {"User-Agent": f"openalex-samples/1.0 (+{email})" if email else "openalex-samples/1.0", "Accept": "application/json"}
    ids = set()
    out = []
    seed_base = int(time.time())
    remaining = n
    while remaining > 0:
        sample_size = min(200, remaining)
        params = {"sample": sample_size, "select": select, "seed": seed_base}
        if email:
            params["mailto"] = email
        if api_key:
            params["api_key"] = api_key
        url = build_url("works", params)
        data = fetch_json(url, headers)
        results = data.get("results", [])
        for r in results:
            rid = r.get("id")
            if rid and rid not in ids:
                ids.add(rid)
                out.append(normalize_row(r, fields))
                remaining -= 1
                if remaining == 0:
                    break
        seed_base += 1
        time.sleep(0.15)
    return out, fields

def main():
    p = argparse.ArgumentParser(prog="download_samples")
    p.add_argument("-n", type=int, required=True)
    p.add_argument("--most-cited", action="store_true")
    p.add_argument("--email", default=os.getenv("OPENALEX_MAILTO"))
    p.add_argument("--api-key", default=os.getenv("OPENALEX_API_KEY"))
    args = p.parse_args()

    ensure_dir("data")
    ts = time.strftime("%Y%m%d_%H%M%S")
    name = f"samples_most_cited_{ts}.csv" if args.most_cited else f"samples_random_{ts}.csv"
    outpath = os.path.join("data", name)
    if args.most_cited:
        rows, fields = fetch_most_cited(args.n, SELECT_FIELDS, args.email, args.api_key)
    else:
        rows, fields = fetch_random(args.n, SELECT_FIELDS, args.email, args.api_key)

    write_csv(outpath, rows, fields, append=False)
    print(outpath)

if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        sys.exit(130)
    except Exception as e:
        print(str(e), file=sys.stderr)
        sys.exit(1)

