library(tidyverse)
library(rstanarm)
library(MASS)
library(scales)
library(patchwork)

theme_set(theme_minimal(base_size = 12) + 
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "gray40"),
    legend.position = "bottom"
  ))

palette_collab <- c("Domestic" = "#2E86AB", "International" = "#E94F37")

target_journals <- c("Annals of Mathematics", "Acta Mathematica", "Inventiones Mathematicae", "Journal of the American Mathematical Society")

papers <- read_csv("data/papers.csv") %>%
  filter(publication_year >= 2005, publication_year <= 2015, journal_name %in% target_journals)

authors <- read_csv("data/authors.csv") %>%
  inner_join(papers %>% dplyr::select(paper_id, publication_year), by = "paper_id") %>%
  mutate(
    seniority = publication_year - first_pub_year,
    valid = !is.na(institution_country) & !is.na(first_pub_year) & seniority < 80
  )

paper_authors <- authors %>%
  group_by(paper_id) %>%
  summarise(
    n_authors_raw = n(),
    n_valid = sum(valid),
    has_invalid = any(!valid),
    international = as.integer(n_distinct(institution_country[valid]) > 1),
    max_seniority = if (any(valid)) max(seniority[valid], na.rm = TRUE) else NA_real_
  ) %>%
  filter(!has_invalid, n_authors_raw > 1, n_valid == n_authors_raw)

analysis <- papers %>%
  inner_join(paper_authors, by = "paper_id") %>%
  transmute(
    citations_9yr = citations_9yr,
    international = international,
    n_authors = n_valid,
    max_seniority = max_seniority,
    references = referenced_works_count,
    year = factor(publication_year)
  ) %>%
  drop_na()

analysis <- analysis %>%
  mutate(collab_type = factor(ifelse(international == 1, "International", "Domestic"),
                               levels = c("Domestic", "International")))

p1 <- ggplot(analysis, aes(x = collab_type, fill = collab_type)) +
  geom_bar(width = 0.6) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(values = palette_collab) +
  labs(title = "Sample Composition by Collaboration Type",
       subtitle = paste0("N = ", nrow(analysis), " multi-author papers from elite math journals (2005-2015)"),
       x = NULL, y = "Number of Papers") +
  theme(legend.position = "none") +
  ylim(0, max(table(analysis$collab_type)) * 1.1)

p2 <- ggplot(analysis, aes(x = citations_9yr, fill = collab_type)) +
  geom_histogram(bins = 40, alpha = 0.7, position = "identity") +
  scale_fill_manual(values = palette_collab, name = "Collaboration") +
  scale_x_continuous(trans = "log1p", breaks = c(0, 10, 50, 100, 250, 500)) +
  labs(title = "Citation Distribution by Collaboration Type",
       subtitle = "9-year citation counts (log scale)",
       x = "Citations (log scale)", y = "Count")

p3 <- ggplot(analysis, aes(x = collab_type, y = citations_9yr, fill = collab_type)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.3) +
  scale_fill_manual(values = palette_collab) +
  scale_y_log10(labels = comma) +
  labs(title = "Citation Comparison",
       subtitle = "Median and distribution",
       x = NULL, y = "9-Year Citations (log scale)") +
  theme(legend.position = "none")

p4 <- analysis %>%
  group_by(year, collab_type) %>%
  summarise(median_cites = median(citations_9yr), .groups = "drop") %>%
  ggplot(aes(x = year, y = median_cites, color = collab_type, group = collab_type)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = palette_collab, name = "Collaboration") +
  labs(title = "Median Citations Over Time",
       subtitle = "By publication year and collaboration type",
       x = "Publication Year", y = "Median 9-Year Citations")

print((p1 | p3) / (p2 | p4) + 
  plot_annotation(title = "Exploratory Data Analysis: International Collaboration in Elite Mathematics",
                  theme = theme(plot.title = element_text(face = "bold", size = 16))))

p5 <- ggplot(analysis, aes(x = factor(n_authors), fill = collab_type)) +
  geom_bar(position = "fill") +
  scale_fill_manual(values = palette_collab, name = "Collaboration") +
  scale_y_continuous(labels = percent) +
  labs(title = "Team Size and Collaboration Type",
       subtitle = "Larger teams more likely to be international",
       x = "Number of Authors", y = "Proportion")

p6 <- ggplot(analysis, aes(x = max_seniority, y = citations_9yr, color = collab_type)) +
  geom_point(alpha = 0.4, size = 2) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 1.2) +
  scale_color_manual(values = palette_collab, name = "Collaboration") +
  scale_y_log10(labels = comma) +
  labs(title = "Seniority vs. Citations",
       subtitle = "Max author seniority (years since first publication)",
       x = "Maximum Author Seniority (years)", y = "9-Year Citations (log)")

print(p5 + p6 + plot_layout(widths = c(1, 1.5)))

mm <- model.matrix(~ international + n_authors + max_seniority + references + year, data = analysis)
beta_names <- colnames(mm)[-1]
beta_means <- rep(0, length(beta_names))
beta_sds <- rep(0.5, length(beta_names))
names(beta_means) <- beta_names
names(beta_sds) <- beta_names
if ("international" %in% beta_names) beta_means["international"] <- 0.15
if ("international" %in% beta_names) beta_sds["international"] <- 0.15
if ("n_authors" %in% beta_names) beta_sds["n_authors"] <- 0.5
if ("max_seniority" %in% beta_names) beta_sds["max_seniority"] <- 0.1
if ("references" %in% beta_names) beta_sds["references"] <- 0.1
beta_sds[grepl("^year", beta_names)] <- 0.5

prior_df <- tibble(
  x = seq(-0.5, 0.8, length.out = 500),
  density = dnorm(x, mean = 0.15, sd = 0.15)
)

p_prior <- ggplot(prior_df, aes(x = x, y = density)) +
  geom_area(fill = "#F4A261", alpha = 0.6) +
  geom_line(color = "#E76F51", linewidth = 1.2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray40") +
  geom_vline(xintercept = 0.15, linetype = "solid", color = "#E76F51", linewidth = 1) +
  annotate("text", x = 0.15, y = max(prior_df$density) * 0.9, 
           label = "Prior mean = 0.15\n(~16% citation boost)", hjust = -0.1, size = 3.5) +
  annotate("text", x = -0.3, y = max(prior_df$density) * 0.5, 
           label = "Prior allows\nnegative effects", hjust = 0.5, size = 3, color = "gray50") +
  labs(title = "Prior Distribution for International Collaboration Effect (β₁)",
       subtitle = "Informed by meta-analytic evidence: N(0.15, 0.15)",
       x = "β₁ (log scale effect)", y = "Density") +
  scale_x_continuous(sec.axis = sec_axis(~ exp(.), name = "IRR (Incidence Rate Ratio)",
                                          breaks = c(0.7, 0.85, 1.0, 1.16, 1.4, 1.6)))

print(p_prior)

bayes_fit <- stan_glm(
  citations_9yr ~ international + n_authors + max_seniority + references + year,
  data = analysis,
  family = neg_binomial_2(link = "log"),
  prior = normal(beta_means, beta_sds, autoscale = FALSE),
  prior_intercept = normal(3.5, 1, autoscale = FALSE),
  prior_aux = exponential(rate = 1, autoscale = FALSE),
  chains = 4,
  iter = 4000,
  warmup = 1000,
  seed = 2025,
  refresh = 0
)

draws <- as.data.frame(as.matrix(bayes_fit))
beta1_name <- grep("^international", colnames(draws), value = TRUE)[1]
posterior_beta1 <- draws[[beta1_name]]
prob_beta1_positive <- mean(posterior_beta1 > 0)
prior_prob_pos <- 1 - pnorm(0, mean = 0.15, sd = 0.15)
posterior_odds <- (1 - prob_beta1_positive) / prob_beta1_positive
prior_odds <- (1 - prior_prob_pos) / prior_prob_pos
bf01 <- posterior_odds / prior_odds

prior_samples <- rnorm(12000, mean = 0.15, sd = 0.15)
comparison_df <- tibble(
  value = c(prior_samples, posterior_beta1),
  distribution = rep(c("Prior", "Posterior"), each = length(prior_samples))
)

p_posterior <- ggplot(comparison_df, aes(x = value, fill = distribution)) +
  geom_density(alpha = 0.6, color = NA) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.8) +
  geom_vline(xintercept = mean(posterior_beta1), color = "#264653", linewidth = 1) +
  scale_fill_manual(values = c("Prior" = "#F4A261", "Posterior" = "#264653"), name = NULL) +
  annotate("label", x = mean(posterior_beta1), y = 0, 
           label = paste0("Posterior mean\n= ", round(mean(posterior_beta1), 3)),
           vjust = -0.5, size = 3, fill = "#264653", color = "white") +
  labs(title = "Prior vs. Posterior: International Collaboration Effect",
       subtitle = paste0("P(β₁ > 0 | data) = ", round(prob_beta1_positive * 100, 1), 
                        "% | Bayes Factor against positive effect: ", round(bf01, 1)),
       x = "β₁ (log scale effect)", y = "Density") +
  theme(legend.position = c(0.85, 0.85))

p_posterior_irr <- ggplot(tibble(irr = exp(posterior_beta1)), aes(x = irr)) +
  geom_histogram(bins = 50, fill = "#264653", alpha = 0.8, color = "white") +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#E63946", linewidth = 1) +
  geom_vline(xintercept = exp(mean(posterior_beta1)), color = "#2A9D8F", linewidth = 1.2) +
  annotate("label", x = 1, y = Inf, label = "No effect\n(IRR = 1)", 
           vjust = 1.5, hjust = 0.5, size = 3, fill = "#E63946", color = "white") +
  labs(title = "Posterior Distribution of Incidence Rate Ratio",
       subtitle = paste0("IRR = ", round(exp(mean(posterior_beta1)), 3), 
                        " [95% CrI: ", round(exp(quantile(posterior_beta1, 0.025)), 3),
                        ", ", round(exp(quantile(posterior_beta1, 0.975)), 3), "]"),
       x = "IRR (International vs. Domestic)", y = "Count") +
  scale_x_continuous(breaks = seq(0.7, 1.3, 0.1))

print(p_posterior / p_posterior_irr)

bayes_coefs <- tibble(
  term = colnames(draws),
  estimate = map_dbl(colnames(draws), ~ mean(draws[[.x]])),
  sd = map_dbl(colnames(draws), ~ sd(draws[[.x]])),
  lo = map_dbl(colnames(draws), ~ quantile(draws[[.x]], 0.025)),
  hi = map_dbl(colnames(draws), ~ quantile(draws[[.x]], 0.975)),
  irr = exp(estimate),
  irr_lo = exp(lo),
  irr_hi = exp(hi)
)

freq_fit <- glm.nb(citations_9yr ~ international + n_authors + max_seniority + references + year, data = analysis)
freq_est <- coef(summary(freq_fit))
freq_ci <- confint(freq_fit)
freq_out <- tibble(
  term = rownames(freq_est),
  estimate = freq_est[, "Estimate"],
  se = freq_est[, "Std. Error"],
  z = freq_est[, "z value"],
  p = freq_est[, "Pr(>|z|)"],
  ci_low = freq_ci[, 1],
  ci_high = freq_ci[, 2],
  irr = exp(freq_est[, "Estimate"]),
  irr_low = exp(freq_ci[, 1]),
  irr_high = exp(freq_ci[, 2]),
  p_one_sided_neg = pnorm(freq_est[, "z value"])
)

posterior_prob <- tibble(term = beta1_name, p_gt_0 = prob_beta1_positive, bf01 = bf01)

coef_compare <- bind_rows(
  bayes_coefs %>% 
    filter(term %in% c("international", "n_authors", "max_seniority", "references")) %>%
    dplyr::select(term, estimate, lo, hi) %>%
    mutate(method = "Bayesian"),
  freq_out %>% 
    filter(term %in% c("international", "n_authors", "max_seniority", "references")) %>%
    dplyr::select(term, estimate, lo = ci_low, hi = ci_high) %>%
    mutate(method = "Frequentist")
) %>%
  mutate(term = factor(term, levels = c("international", "n_authors", "max_seniority", "references"),
                       labels = c("International", "N Authors", "Max Seniority", "References")))

p_coef <- ggplot(coef_compare, aes(x = term, y = estimate, color = method)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.4), 
                  size = 0.8, linewidth = 1) +
  scale_color_manual(values = c("Bayesian" = "#264653", "Frequentist" = "#E76F51"), name = "Method") +
  coord_flip() +
  labs(title = "Coefficient Estimates: Bayesian vs. Frequentist",
       subtitle = "Points show estimates, bars show 95% intervals",
       x = NULL, y = "Coefficient (log scale)") +
  theme(legend.position = "bottom")

irr_compare <- bind_rows(
  bayes_coefs %>% 
    filter(term %in% c("international", "n_authors")) %>%
    dplyr::select(term, irr, irr_lo, irr_hi) %>%
    mutate(method = "Bayesian"),
  freq_out %>% 
    filter(term %in% c("international", "n_authors")) %>%
    dplyr::select(term, irr, irr_lo = irr_low, irr_hi = irr_high) %>%
    mutate(method = "Frequentist")
) %>%
  mutate(term = factor(term, levels = c("international", "n_authors"),
                       labels = c("International\nCollaboration", "Additional\nAuthor")))

p_irr <- ggplot(irr_compare, aes(x = term, y = irr, color = method)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "#E63946", linewidth = 1) +
  geom_pointrange(aes(ymin = irr_lo, ymax = irr_hi), position = position_dodge(width = 0.4),
                  size = 1, linewidth = 1.2) +
  scale_color_manual(values = c("Bayesian" = "#264653", "Frequentist" = "#E76F51"), name = "Method") +
  annotate("text", x = 0.5, y = 1, label = "No effect", hjust = 0, color = "#E63946", fontface = "italic") +
  labs(title = "Incidence Rate Ratios (Key Effects)",
       subtitle = "Values < 1 indicate fewer citations; > 1 indicate more citations",
       x = NULL, y = "IRR (multiplicative effect on citations)") +
  theme(legend.position = "bottom")

print(p_coef + p_irr)

p_summary <- ggplot() +
  annotate("rect", xmin = 0, xmax = 10, ymin = 0, ymax = 10, fill = "#F8F9FA") +
  annotate("text", x = 5, y = 9, label = "KEY FINDINGS", fontface = "bold", size = 6, color = "#264653") +
  annotate("text", x = 5, y = 7.2, size = 4, hjust = 0.5, color = "#1D3557",
           label = paste0("International Collaboration Effect (IRR): ", 
                         round(exp(mean(posterior_beta1)), 3))) +
  annotate("text", x = 5, y = 6.2, size = 3.5, hjust = 0.5, color = "gray40",
           label = paste0("95% Credible Interval: [", 
                         round(exp(quantile(posterior_beta1, 0.025)), 3), ", ",
                         round(exp(quantile(posterior_beta1, 0.975)), 3), "]")) +
  annotate("text", x = 5, y = 4.8, size = 4, hjust = 0.5, color = "#1D3557",
           label = paste0("P(positive effect | data) = ", round(prob_beta1_positive * 100, 1), "%")) +
  annotate("text", x = 5, y = 3.8, size = 4, hjust = 0.5, color = "#1D3557",
           label = paste0("Bayes Factor (H₀: no benefit): ", round(bf01, 1))) +
  annotate("text", x = 5, y = 2.2, size = 3.5, hjust = 0.5, color = "#457B9D", fontface = "italic",
           label = "Evidence suggests international collaboration does NOT\nincrease citations in elite mathematics journals") +
  theme_void() +
  coord_cartesian(xlim = c(0, 10), ylim = c(0, 10))

print(p_summary)

saveRDS(
  list(
    bayes_fit = bayes_fit,
    bayes_coefs = bayes_coefs,
    posterior_prob = posterior_prob,
    freq_fit = freq_fit,
    freq_out = freq_out
  ),
  "results.rds"
)

print(posterior_prob)

print(bayes_coefs %>% filter(term == beta1_name))


print(freq_out %>% filter(term == "international"))
