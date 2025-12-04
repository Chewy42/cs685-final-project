import argparse
import csv
import json
import os
import time
import urllib.parse
import urllib.request

BASE_URL = "https://api.openalex.org"
SOURCE_IDS = {
    "https://openalex.org/S45918994": "Annals of Mathematics",
    "https://openalex.org/S113542759": "Acta Mathematica",
    "https://openalex.org/S98347115": "Inventiones Mathematicae",
    "https://openalex.org/S130224168": "Journal of the American Mathematical Society",
}


class HttpError(Exception):
    pass


def ensure_dir(path):
    if not os.path.isdir(path):
        os.makedirs(path, exist_ok=True)


def build_url(path, params=None):
    if not params:
        return f"{BASE_URL}/{path}"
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


def strip_openalex_id(oid):
    if not oid:
        return None
    return oid.rsplit("/", 1)[-1]


def compute_citations_9yr(counts_by_year, pub_year):
    if not isinstance(counts_by_year, list) or pub_year is None:
        return None
    return sum(
        entry.get("cited_by_count", 0)
        for entry in counts_by_year
        if isinstance(entry, dict)
        and isinstance(entry.get("year"), int)
        and pub_year <= entry["year"] <= pub_year + 9
    )


def fetch_author_first_year(author_id, headers, cache, api_key=None):
    if author_id in cache:
        return cache[author_id]
    short_id = strip_openalex_id(author_id)
    if not short_id:
        cache[author_id] = None
        return None
    params = {"select": "counts_by_year"}
    if api_key:
        params["api_key"] = api_key
    url = build_url(f"authors/{short_id}", params)
    try:
        data = fetch_json(url, headers)
    except HttpError:
        cache[author_id] = None
        return None
    cby = data.get("counts_by_year") or []
    years = []
    for entry in cby:
        if not isinstance(entry, dict):
            continue
        year = entry.get("year")
        works_ct = entry.get("works_count")
        if isinstance(year, int) and isinstance(works_ct, int) and works_ct > 0:
            years.append(year)
    first_year = min(years) if years else None
    cache[author_id] = first_year
    return first_year


def fetch_all_works(source_id, headers, api_key=None):
    cursor = "*"
    while True:
        params = {
            "filter": f"primary_location.source.id:{source_id},publication_year:2005-2015",
            "per-page": 200,
            "cursor": cursor,
            "select": "id,display_name,publication_year,type,referenced_works_count,cited_by_count,counts_by_year,authorships,primary_location",
        }
        if api_key:
            params["api_key"] = api_key
        url = build_url("works", params)
        data = fetch_json(url, headers)
        results = data.get("results") or []
        for r in results:
            yield r
        cursor = data.get("meta", {}).get("next_cursor")
        if not cursor:
            break
        time.sleep(0.15)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--email", default=os.getenv("OPENALEX_MAILTO"))
    p.add_argument("--api-key", dest="api_key", default=os.getenv("OPENALEX_API_KEY"))
    p.add_argument("--out-dir", default="data")
    p.add_argument("--max-papers", type=int)
    args = p.parse_args()

    ensure_dir(args.out_dir)
    headers = {
        "User-Agent": f"openalex-dataset/1.0 (+{args.email})" if args.email else "openalex-dataset/1.0",
        "Accept": "application/json",
    }
    paper_rows = []
    author_rows = []
    author_cache = {}
    total = 0

    for sid, journal_name in SOURCE_IDS.items():
        for w in fetch_all_works(sid, headers, args.api_key):
            if args.max_papers and total >= args.max_papers:
                break
            pub_year = w.get("publication_year")
            if not isinstance(pub_year, int):
                continue
            if not (2005 <= pub_year <= 2015):
                continue
            counts_by_year = w.get("counts_by_year")
            c9 = compute_citations_9yr(counts_by_year, pub_year)
            ref_count = w.get("referenced_works_count")
            if c9 is None or ref_count is None:
                continue
            work_id = w.get("id")
            paper_rows.append(
                {
                    "paper_id": work_id,
                    "journal_name": journal_name,
                    "publication_year": pub_year,
                    "citations_9yr": c9,
                    "referenced_works_count": ref_count,
                }
            )
            total += 1
            auths = w.get("authorships") or []
            for a in auths:
                author = a.get("author") or {}
                author_id = author.get("id")
                author_name = author.get("display_name")
                insts = a.get("institutions") or []
                countries = [inst.get("country_code") for inst in insts if inst.get("country_code")]
                country = countries[0] if countries else None
                first_pub_year = fetch_author_first_year(author_id, headers, author_cache, args.api_key) if author_id else None
                author_rows.append(
                    {
                        "paper_id": work_id,
                        "author_id": author_id,
                        "author_name": author_name,
                        "institution_country": country,
                        "first_pub_year": first_pub_year,
                    }
                )
        time.sleep(0.2)
        if args.max_papers and total >= args.max_papers:
            break

    papers_path = os.path.join(args.out_dir, "papers.csv")
    authors_path = os.path.join(args.out_dir, "authors.csv")
    with open(papers_path, "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(
            f,
            fieldnames=[
                "paper_id",
                "journal_name",
                "publication_year",
                "citations_9yr",
                "referenced_works_count",
            ],
        )
        writer.writeheader()
        writer.writerows(paper_rows)
    with open(authors_path, "w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(
            f,
            fieldnames=["paper_id", "author_id", "author_name", "institution_country", "first_pub_year"],
        )
        writer.writeheader()
        writer.writerows(author_rows)
    print(f"wrote {len(paper_rows)} papers to {papers_path}")
    print(f"wrote {len(author_rows)} author rows to {authors_path}")


if __name__ == "__main__":
    main()
