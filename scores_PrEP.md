PHQ-9 Item Scores and PrEP Adherence
================
Amitra Hoq
2026-12-06

# Methods

Following Ouma et al. (2025), modified Poisson regression with robust
standard errors was used to estimate risk ratios (RR). Because few
participants were adherent (25 in the published study; 24 in our
analytic sample), the published study did not model adherence. We report
item-level and interaction models as exploratory, alongside logistic
regression for comparison with our analysis of how moderate-to-severe
depressive symptoms are associated with PrEP adherence in the past 7
days.

# 1. Analytic Sample

``` r
# loading and cleaning the data (renames columns; yes/no variables recoded to 1/0)
kenya_df =
  load_kenya_df() |>
  clean_data(rename_cols = TRUE)

# PHQ-9 items (phq_1 to phq_9, each scored 0-3) used for the total score
phq_items = paste0("phq_", 1:9)

# individual questions modelled in Section 3: nine symptoms + past-year depression
all_items = paste0("phq_", 1:10)

# readable labels for PHQ questions (from the study codebook)
phq_labels = c(
  phq_1 = "1. Down, depressed, irritable, hopeless",
  phq_2 = "2. Little interest or pleasure",
  phq_3 = "3. Sleep problems",
  phq_4 = "4. Appetite/weight changes",
  phq_5 = "5. Tired/little energy",
  phq_6 = "6. Feeling bad about self",
  phq_7 = "7. Trouble concentrating",
  phq_8 = "8. Slowed down or restless",
  phq_9 = "9. Thoughts of death/self-harm",
  phq_10 = "10. Depressed most days, past year (yes/no)",
  phq_11 = "11. Functional difficulty (0-4)"
)

# defining the analytical sample: PrEP users with 7-day adherence data
phq_df =
  kenya_df |>
  filter(
    prep_use == 1,
    !is.na(adherence_7d)
  ) |>
  mutate(
    adherence = adherence_7d,
    phq_total = rowSums(across(all_of(phq_items))),
    phq_total_5 = phq_total / 5
  )

# examining analytical sample dimensions
dim(phq_df)
```

    ## [1] 57 34

``` r
# checking that total score >= 10 matches `depressiveb`
phq_df |>
  count(phq_total >= 10, depressiveb)
```

    ## # A tibble: 2 × 3
    ##   `phq_total >= 10` depressiveb     n
    ##   <lgl>                   <dbl> <int>
    ## 1 FALSE                       0    49
    ## 2 TRUE                        1     8

### Summarizing the Analytic Sample

The analytic sample comprised of 57 PrEP users with available 7-day
adherence information, of whom 24 (42.1%) were adherent and 33 (57.9%)
were not adherent. Two participants from the full dataset were not
included: one (50-008) reported no PrEP use but was classified as
adherent, and one (50-067) reported PrEP use but had missing adherence
information. The published study appears to have counted 50-008 as
adherent, which explains why it reports 25 adherent participants rather
than 24.

The PHQ-9 total score, calculated as the sum of items 1-9, reproduced
the dataset’s moderate-to-severe indicator: all 8 participants scoring
10 or above had `depressiveb = 1`, and the remaining 49 did not. This
confirms that the total score and the binary depressive symptom status
used in Section 1 come from the same measure, so the continuous score
can be used to examine the same question with more information.

# 2. Descriptive Analysis

## 2.1 PHQ-9 Total Score by Adherence Status

``` r
# summarizing PHQ-9 total score by adherence status
phq_df |>
  mutate(adherence_status = if_else(adherence == 1, "Adherent", "Non-adherent")) |>
  group_by(adherence_status) |>
  summarize(
    n = n(),
    mean_phq = mean(phq_total),
    sd_phq = sd(phq_total),
    median_phq = median(phq_total),
    q1 = quantile(phq_total, 0.25),
    q3 = quantile(phq_total, 0.75)
  ) |>
  knitr::kable(digits = 2, caption = "PHQ-9 total score by 7-day PrEP adherence")
```

| adherence_status |   n | mean_phq | sd_phq | median_phq |   q1 |   q3 |
|:-----------------|----:|---------:|-------:|-----------:|-----:|-----:|
| Adherent         |  24 |     4.38 |   3.44 |          4 | 1.75 | 6.25 |
| Non-adherent     |  33 |     5.85 |   4.56 |          6 | 1.00 | 9.00 |

PHQ-9 total score by 7-day PrEP adherence

``` r
# Wilcoxon rank-sum test comparing total score distributions
wilcox.test(phq_total ~ adherence, data = phq_df, exact = FALSE) |>
  tidy()
```

    ## # A tibble: 1 × 4
    ##   statistic p.value method                                           alternative
    ##       <dbl>   <dbl> <chr>                                            <chr>      
    ## 1      472.   0.222 Wilcoxon rank sum test with continuity correcti… two.sided

``` r
# boxplot of PHQ-9 total score by adherence
phq_df |>
  mutate(adherence_status = if_else(adherence == 1, "Adherent", "Non-adherent")) |>
  ggplot(aes(x = adherence_status, y = phq_total, fill = adherence_status)) +
  geom_boxplot(width = 0.5, alpha = 0.6, outlier.shape = NA) +
  geom_jitter(width = 0.1, height = 0.15, alpha = 0.6) +
  geom_hline(yintercept = 10, linetype = "dashed", colour = "grey50") +
  labs(
    title = "PHQ-9 Total Score by 7-Day PrEP Adherence",
    subtitle = "Dashed line = moderate-to-severe cut-off (10)",
    x = NULL,
    y = "PHQ-9 total score (0-27)"
  ) +
  theme(legend.position = "none")
```

<img src="scores_PrEP_files/figure-gfm/total_score_by_adherence-1.png" alt="" width="90%" />

### Summarizing the Total Score Distributions

Non-adherent participants had higher PHQ-9 total scores than adherent
participants (mean = 5.85, SD = 4.56 vs. mean 4.38, SD = 3.44; median 6
vs. 4). However, the distributions overlapped, and the difference was
not statistically significant (Wilcoxon rank-sum p = 0.22). Scores in
the sample ranged from 0 to 16, and most participants in both groups
scored below the moderate-to-severe cut-off of 10.

PrEP adherence declined steadily across PHQ-9 severity bands: 48.1% (13
of 27) among participants with minimal symptoms, 40.9% (9 of 22) with
mild symptoms, 33.3% (2 of 6) with moderate symptoms, and 0% (0 of 2)
with moderately severe symptoms. This gradient is consistent with an
inverse dose-response relationship between depressive symptoms and
adherence, although the higher severity bands contain very few
participants.

## 2.2 Item-Level Scores by Adherence Status

``` r
# long format: one row per participant per item
phq_long =
  phq_df |>
  select(pt_id, adherence, all_of(phq_items)) |>
  pivot_longer(
    cols = all_of(phq_items),
    names_to = "item",
    values_to = "score"
  ) |>
  mutate(
    item_label = factor(phq_labels[item], levels = rev(phq_labels)),
    adherence_status = if_else(adherence == 1, "Adherent", "Non-adherent")
  )

# mean score and % endorsing (score >= 1) by item and adherence
item_summary =
  phq_long |>
  group_by(item_label, adherence_status) |>
  summarize(
    mean_score = mean(score),
    pct_endorsed = mean(score >= 1) * 100,
    .groups = "drop"
  )

item_summary |>
  pivot_wider(
    names_from = adherence_status,
    values_from = c(mean_score, pct_endorsed)
  ) |>
  arrange(desc(item_label)) |>
  knitr::kable(
    digits = 2,
    col.names = c("PHQ-9 item", "Mean (adherent)", "Mean (non-adherent)",
                  "% endorsed (adherent)", "% endorsed (non-adherent)"),
    caption = "PHQ-9 item scores by 7-day PrEP adherence"
  )
```

| PHQ-9 item | Mean (adherent) | Mean (non-adherent) | % endorsed (adherent) | % endorsed (non-adherent) |
|:---|---:|---:|---:|---:|
| 1\. Down, depressed, irritable, hopeless | 0.71 | 0.94 | 54.17 | 60.61 |
| 2\. Little interest or pleasure | 0.71 | 0.79 | 50.00 | 54.55 |
| 3\. Sleep problems | 0.50 | 0.85 | 33.33 | 51.52 |
| 4\. Appetite/weight changes | 0.50 | 0.88 | 33.33 | 54.55 |
| 5\. Tired/little energy | 0.50 | 0.94 | 37.50 | 60.61 |
| 6\. Feeling bad about self | 0.46 | 0.55 | 37.50 | 36.36 |
| 7\. Trouble concentrating | 0.29 | 0.45 | 25.00 | 33.33 |
| 8\. Slowed down or restless | 0.38 | 0.24 | 25.00 | 15.15 |
| 9\. Thoughts of death/self-harm | 0.33 | 0.21 | 16.67 | 18.18 |

PHQ-9 item scores by 7-day PrEP adherence

``` r
# dot plot of mean item scores
item_summary |>
  ggplot(aes(x = mean_score, y = item_label, colour = adherence_status)) +
  geom_line(aes(group = item_label), colour = "grey70") +
  geom_point(size = 3) +
  labs(
    title = "Mean PHQ-9 Item Score by PrEP Adherence",
    x = "Mean item score (0-3)",
    y = NULL,
    colour = NULL
  ) +
  theme(plot.title.position = "plot")
```

<img src="scores_PrEP_files/figure-gfm/item_scores_by_adherence-1.png" alt="" width="90%" />

### Summarizing Item-Level Scores

For seven of the nine PHQ-9 symptoms (items 1-7), non-adherent
participants had higher mean scores than adherent participants, and for
six of these they also endorsed the symptom (score of 1 or more) more
often. The largest differences were in somatic symptoms: tiredness or
little energy (item 5) was endorsed by 60.6% of non-adherent versus
37.5% of adherent participants, appetite or weight changes (item 4) by
54.5% versus 33.3%, and sleep problems (item 3) by 51.5% versus 33.3%.
Differences in the core mood items were smaller: feeling down,
depressed, irritable or hopeless (item 1) was endorsed by 60.6% versus
54.2%, and little interest or pleasure (item 2) by 54.5% versus 50.0%.

Two items showed the opposite pattern. Psychomotor changes (item 8) were
endorsed more often by adherent participants (25.0% vs. 15.2%), and
thoughts of death or self-harm (item 9) had a slightly higher mean score
among adherent participants (33.0% vs. 21.0%), although endorsement was
similar (16.7% vss 18.2%). Both items had low endorsement overall, so
these differences rest on a small number of participants.

These descriptive patterns suggest that any association between
depressive symptoms and adherence may be driven more by somatic symptoms
(energy, appetite, and sleep) than by mood symptoms.

# 3. Individual PHQ Items vs. PrEP Adherence (`phq_1` to `phq_10`)

Each PHQ-9 item was entered in its own unadjusted model. Items 1-9 are
scored 0-3, so estimates are per one-point increase. Item 10 (depressed
most days in the past year) is yes/no, so its estimate compares “yes”
with “no”. Two approaches were used:

- **Logistic regression** gives the odds ratio (OR) of adherence.
- **Modified Poisson regression** (Poisson GLM with robust sandwich
  standard errors; Zou, 2004) gives the RR. Adherence is common here (24
  of 57, 42%), so the OR overstates the RR, and the RR is easier to
  interpret.

Holm adjustment accounts for the 10 tests in each approach. The
functional difficulty question (phq_11) is not a symptom and is analysed
separately in Section 4.

``` r
# response distribution of every question in the analytical sample
phq_df |>
  select(all_of(c(all_items, "phq_11"))) |>
  pivot_longer(everything(), names_to = "item", values_to = "score") |>
  count(item, score) |>
  pivot_wider(names_from = score, values_from = n, values_fill = 0, names_prefix = "score_") |>
  arrange(as.numeric(str_remove(item, "phq_"))) |>
  knitr::kable(caption = "Response distribution of each PHQ question (PrEP users)")
```

| item   | score_0 | score_1 | score_2 | score_3 | score_4 |
|:-------|--------:|--------:|--------:|--------:|--------:|
| phq_1  |      24 |      21 |       9 |       3 |       0 |
| phq_2  |      27 |      20 |       7 |       3 |       0 |
| phq_3  |      32 |      16 |       3 |       6 |       0 |
| phq_4  |      31 |      14 |       9 |       3 |       0 |
| phq_5  |      28 |      20 |       4 |       5 |       0 |
| phq_6  |      36 |      14 |       6 |       1 |       0 |
| phq_7  |      40 |      13 |       3 |       1 |       0 |
| phq_8  |      46 |       7 |       2 |       2 |       0 |
| phq_9  |      47 |       7 |       1 |       2 |       0 |
| phq_10 |      20 |      37 |       0 |       0 |       0 |
| phq_11 |      14 |      21 |      16 |       5 |       1 |

Response distribution of each PHQ question (PrEP users)

``` r
# robust (HC0 sandwich) standard errors for a Poisson GLM, written out so that
# no extra packages are needed (gives the same result as sandwich::vcovHC(type = "HC0"))
tidy_modified_poisson = function(model) {
  X = model.matrix(model)
  mu = fitted(model)
  y = model$y
  bread = solve(crossprod(X, X * mu))
  meat = crossprod(X * (y - mu))
  robust_se = sqrt(diag(bread %*% meat %*% bread))

  tibble(
    term = names(coef(model)),
    log_rr = coef(model),
    std.error = robust_se
  ) |>
    mutate(
      estimate = exp(log_rr),
      conf.low = exp(log_rr - qnorm(0.975) * std.error),
      conf.high = exp(log_rr + qnorm(0.975) * std.error),
      p.value = 2 * pnorm(-abs(log_rr / std.error))
    ) |>
    select(term, estimate, std.error, conf.low, conf.high, p.value)
}
```

``` r
# logistic regression: one model per question
item_logistic =
  map_dfr(all_items, \(item) {
    glm(
      reformulate(item, response = "adherence"),
      data = phq_df,
      family = binomial(link = "logit")
    ) |>
      tidy(conf.int = TRUE, exponentiate = TRUE) |>
      filter(term == item)
  }) |>
  mutate(
    model = "Logistic (OR)",
    p_holm = p.adjust(p.value, method = "holm")
  )

# modified Poisson regression: one model per question
item_poisson =
  map_dfr(all_items, \(item) {
    glm(
      reformulate(item, response = "adherence"),
      data = phq_df,
      family = poisson(link = "log")
    ) |>
      tidy_modified_poisson() |>
      filter(term == item)
  }) |>
  mutate(
    model = "Modified Poisson (RR)",
    p_holm = p.adjust(p.value, method = "holm")
  )

item_results =
  bind_rows(item_logistic, item_poisson) |>
  mutate(item_label = factor(phq_labels[term], levels = rev(phq_labels)))

# side-by-side table
item_results |>
  mutate(est_ci = sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high)) |>
  select(item_label, model, est_ci, p.value, p_holm) |>
  pivot_wider(
    names_from = model,
    values_from = c(est_ci, p.value, p_holm),
    names_glue = "{model}: {.value}"
  ) |>
  arrange(desc(item_label)) |>
  select(
    item_label,
    starts_with("Logistic"),
    starts_with("Modified")
  ) |>
  knitr::kable(
    digits = 3,
    col.names = c("Question", "OR (95% CI)", "P-value", "Holm p",
                  "RR (95% CI)", "P-value", "Holm p"),
    caption = "PrEP adherence by PHQ question (unadjusted; per 1-point increase for items 1-9, yes vs no for item 10)"
  )
```

| Question | OR (95% CI) | P-value | Holm p | RR (95% CI) | P-value | Holm p |
|:---|:---|---:|---:|:---|---:|---:|
| 1\. Down, depressed, irritable, hopeless | 0.73 (0.38-1.35) | 0.329 | 1.000 | 0.83 (0.58-1.19) | 0.306 | 1 |
| 2\. Little interest or pleasure | 0.90 (0.47-1.65) | 0.732 | 1.000 | 0.94 (0.65-1.36) | 0.736 | 1 |
| 3\. Sleep problems | 0.67 (0.35-1.18) | 0.191 | 1.000 | 0.78 (0.52-1.16) | 0.217 | 1 |
| 4\. Appetite/weight changes | 0.61 (0.31-1.12) | 0.130 | 1.000 | 0.74 (0.47-1.15) | 0.175 | 1 |
| 5\. Tired/little energy | 0.56 (0.27-1.04) | 0.087 | 0.873 | 0.69 (0.44-1.09) | 0.116 | 1 |
| 6\. Feeling bad about self | 0.86 (0.40-1.72) | 0.667 | 1.000 | 0.91 (0.60-1.38) | 0.659 | 1 |
| 7\. Trouble concentrating | 0.68 (0.26-1.52) | 0.371 | 1.000 | 0.78 (0.46-1.34) | 0.371 | 1 |
| 8\. Slowed down or restless | 1.31 (0.61-2.96) | 0.486 | 1.000 | 1.15 (0.81-1.63) | 0.438 | 1 |
| 9\. Thoughts of death/self-harm | 1.31 (0.59-3.17) | 0.502 | 1.000 | 1.15 (0.84-1.58) | 0.388 | 1 |
| 10\. Depressed most days, past year (yes/no) | 0.44 (0.14-1.33) | 0.151 | 1.000 | 0.64 (0.35-1.15) | 0.137 | 1 |

PrEP adherence by PHQ question (unadjusted; per 1-point increase for
items 1-9, yes vs no for item 10)

``` r
# forest plot comparing OR and RR for each question
item_results |>
  ggplot(aes(x = estimate, y = item_label, colour = model)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.3,
    orientation = "y",
    position = position_dodge(width = 0.6)
  ) +
  geom_point(size = 2.5, position = position_dodge(width = 0.6)) +
  scale_x_log10() +
  labs(
    title = "PHQ Questions and 7-Day PrEP Adherence",
    x = "Estimate (log scale)",
    y = NULL,
    colour = NULL
  ) +
  theme(plot.title.position = "plot")
```

<img src="scores_PrEP_files/figure-gfm/item_models-1.png" alt="" width="90%" />

### Summarizing the Unadjusted Item-Level Models

No individual PHQ question was statistically significantly associated
with 7-day oral PrEP adherence in unadjusted logistic or modified
Poisson regression, before or after Holm correction. Consistent with the
descriptive results, the strongest associations were inverse and
involved somatic symptoms. Each one-point increase in tiredness or
little energy (item 5) was associated with lower odds of adherence (OR =
0.56, 95% CI: 0.27-1.04, p = 0.087) and an estimated 31% lower
probability of adherence (RR = 0.69, 95% CI: 0.44-1.09). Appetite or
weight changes (item 4; OR = 0.61, 95% CI: 0.31-1.12, p = 0.130) and
sleep problems (item 3; OR = 0.67, 95% CI: 0.35-1.18, p = 0.191) showed
similar inverse associations. Participants who reported feeling
depressed most days in the past year (item 10) had lower odds of
adherence than those who did not (OR = 0.44, 95% CI: 0.14-1.33, p =
0.151; RR = 0.64, 95% CI: 0.35-1.15).

Eight of the ten PHQ-9 items had estimates below 1. Psychomotor changes
(item 8) and thoughts of death or self-harm (item 9) had estimates above
1 (OR = 1.31 for each), but with wide confidence intervals. All
Holm-adjusted p-values were 0.87 or higher.

RRs were consistently closer to the null than ORs. This is expected
because adherence was common (42%), so ORs exaggerate the relative
difference in probability. Both methods agreed on the direction of every
estimate.

## 3.1 Adjusted Item-Level Models

Each question was refitted with age (`under21`) and educational
attainment (`educatb`), the same adjustment set as Section 1.

``` r
# adjusted logistic regression: one model per question
item_logistic_adj =
  map_dfr(all_items, \(item) {
    glm(
      reformulate(c(item, "under21", "educatb"), response = "adherence"),
      data = phq_df,
      family = binomial(link = "logit")
    ) |>
      tidy(conf.int = TRUE, exponentiate = TRUE) |>
      filter(term == item)
  }) |>
  mutate(
    model = "Logistic (OR)",
    p_holm = p.adjust(p.value, method = "holm")
  )

# adjusted modified Poisson regression: one model per question
item_poisson_adj =
  map_dfr(all_items, \(item) {
    glm(
      reformulate(c(item, "under21", "educatb"), response = "adherence"),
      data = phq_df,
      family = poisson(link = "log")
    ) |>
      tidy_modified_poisson() |>
      filter(term == item)
  }) |>
  mutate(
    model = "Modified Poisson (RR)",
    p_holm = p.adjust(p.value, method = "holm")
  )

item_results_adj =
  bind_rows(item_logistic_adj, item_poisson_adj) |>
  mutate(item_label = factor(phq_labels[term], levels = rev(phq_labels)))

# adjusted table
item_results_adj |>
  mutate(est_ci = sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high)) |>
  select(item_label, model, est_ci, p.value, p_holm) |>
  pivot_wider(
    names_from = model,
    values_from = c(est_ci, p.value, p_holm),
    names_glue = "{model}: {.value}"
  ) |>
  arrange(desc(item_label)) |>
  select(
    item_label,
    starts_with("Logistic"),
    starts_with("Modified")
  ) |>
  knitr::kable(
    digits = 3,
    col.names = c("Question", "aOR (95% CI)", "P-value", "Holm p",
                  "aRR (95% CI)", "P-value", "Holm p"),
    caption = "PrEP adherence by PHQ question, adjusted for age and education"
  )
```

| Question | aOR (95% CI) | P-value | Holm p | aRR (95% CI) | P-value | Holm p |
|:---|:---|---:|---:|:---|---:|---:|
| 1\. Down, depressed, irritable, hopeless | 0.60 (0.28-1.19) | 0.159 | 1.000 | 0.75 (0.50-1.11) | 0.148 | 1.000 |
| 2\. Little interest or pleasure | 0.84 (0.43-1.58) | 0.594 | 1.000 | 0.91 (0.62-1.33) | 0.613 | 1.000 |
| 3\. Sleep problems | 0.67 (0.34-1.18) | 0.187 | 1.000 | 0.78 (0.52-1.15) | 0.211 | 1.000 |
| 4\. Appetite/weight changes | 0.56 (0.27-1.05) | 0.091 | 0.823 | 0.71 (0.44-1.13) | 0.147 | 1.000 |
| 5\. Tired/little energy | 0.50 (0.22-0.97) | 0.063 | 0.629 | 0.66 (0.41-1.05) | 0.080 | 0.798 |
| 6\. Feeling bad about self | 0.84 (0.39-1.70) | 0.624 | 1.000 | 0.90 (0.59-1.38) | 0.627 | 1.000 |
| 7\. Trouble concentrating | 0.65 (0.25-1.47) | 0.332 | 1.000 | 0.77 (0.46-1.29) | 0.323 | 1.000 |
| 8\. Slowed down or restless | 1.29 (0.60-2.91) | 0.507 | 1.000 | 1.15 (0.79-1.65) | 0.470 | 1.000 |
| 9\. Thoughts of death/self-harm | 1.36 (0.60-3.29) | 0.456 | 1.000 | 1.18 (0.82-1.69) | 0.381 | 1.000 |
| 10\. Depressed most days, past year (yes/no) | 0.44 (0.14-1.32) | 0.146 | 1.000 | 0.64 (0.35-1.15) | 0.132 | 1.000 |

PrEP adherence by PHQ question, adjusted for age and education

``` r
# comparing unadjusted and adjusted risk ratios
bind_rows(
  item_poisson |> mutate(adjustment = "Unadjusted"),
  item_poisson_adj |> mutate(adjustment = "Adjusted (age, education)")
) |>
  mutate(
    item_label = factor(phq_labels[term], levels = rev(phq_labels)),
    adjustment = fct_inorder(adjustment)
  ) |>
  ggplot(aes(x = estimate, y = item_label, colour = adjustment)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.3,
    orientation = "y",
    position = position_dodge(width = 0.6)
  ) +
  geom_point(size = 2.5, position = position_dodge(width = 0.6)) +
  scale_x_log10() +
  labs(
    title = "Unadjusted and Adjusted Risk Ratios by PHQ Question",
    x = "Risk Ratio (log scale)",
    y = NULL,
    colour = NULL
  ) +
  theme(plot.title.position = "plot")
```

<img src="scores_PrEP_files/figure-gfm/item_models_adjusted-1.png" alt="" width="90%" />

### Summarizing the Adjusted Item-Level Models

Adjustment for age and education changed the item-level estimates
slightly, indicating little confounding by these variables. Tiredness or
little energy (item 5) remained the strongest association (adjusted OR =
0.50, 95% CI: 0.22-0.97, p = 0.063; adjusted RR = 0.66, 95% CI:
0.41-1.05, p = 0.080). The profile-likelihood confidence interval for
the adjusted OR excluded 1, while the Wald p-value narrowly exceeded
0.05; this borderline result should be interpreted as weak evidence
rather than a clear association. The association for feeling down,
depressed, irritable or hopeless (item 1) strengthened after adjustment
(OR = 0.73 unadjusted versus 0.60 adjusted, p = 0.159), as did appetite
or weight changes (item 4; adjusted OR = 0.56, 95% CI: 0.27-1.05, p =
0.091).

No adjusted estimate remained close to significance after Holm
correction (smallest Holm p = 0.63). The forest plot shows that
unadjusted and adjusted risk ratios overlapped almost completely for
every question. Overall, adjustment did not change the interpretation:
somatic symptoms showed the most consistent inverse association with
adherence, but the evidence was not statistically conclusive.

# 4. Functional Difficulty (phq_11) and PrEP Adherence

`phq_11` asks how difficult the problems on the form have made it to
work, take care of things at home or get along with other people (0-4).
It is not part of the PHQ-9 total. It was analysed as a score (per
level), as two yes/no cut-offs, and adjusted for the PHQ-9 total score
to ask whether difficulty is related to adherence beyond symptom
severity.

``` r
phq_df =
  phq_df |>
  mutate(
    difficulty_any = as.integer(phq_11 >= 1),
    difficulty_high = as.integer(phq_11 >= 2)
  )

# adherence by difficulty level
phq_df |>
  count(phq_11, adherence) |>
  pivot_wider(
    names_from = adherence,
    values_from = n,
    values_fill = 0,
    names_prefix = "adherent_"
  ) |>
  knitr::kable(caption = "PrEP adherence by functional difficulty level")
```

| phq_11 | adherent_0 | adherent_1 |
|-------:|-----------:|-----------:|
|      0 |          9 |          5 |
|      1 |         13 |          8 |
|      2 |          8 |          8 |
|      3 |          2 |          3 |
|      4 |          1 |          0 |

PrEP adherence by functional difficulty level

``` r
# model formulas
difficulty_models = list(
  "Per level (0-4)" = adherence ~ phq_11,
  "Any difficulty (>= 1)" = adherence ~ difficulty_any,
  "Higher difficulty (>= 2)" = adherence ~ difficulty_high,
  "Per level, adjusted for PHQ-9 total" = adherence ~ phq_11 + phq_total_5
)

difficulty_terms = c("phq_11", "difficulty_any", "difficulty_high")

# logistic regression (OR)
difficulty_logistic =
  imap_dfr(difficulty_models, \(fm, name) {
    glm(fm, data = phq_df, family = binomial(link = "logit")) |>
      tidy(conf.int = TRUE, exponentiate = TRUE) |>
      filter(term %in% difficulty_terms) |>
      mutate(model = name)
  })

# modified Poisson regression (RR)
difficulty_poisson =
  imap_dfr(difficulty_models, \(fm, name) {
    glm(fm, data = phq_df, family = poisson(link = "log")) |>
      tidy_modified_poisson() |>
      filter(term %in% difficulty_terms) |>
      mutate(model = name)
  })

left_join(
  difficulty_logistic |>
    mutate(or_ci = sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high)) |>
    select(model, or_ci, or_p = p.value),
  difficulty_poisson |>
    mutate(rr_ci = sprintf("%.2f (%.2f-%.2f)", estimate, conf.low, conf.high)) |>
    select(model, rr_ci, rr_p = p.value),
  by = "model"
) |>
  knitr::kable(
    digits = 3,
    col.names = c("Model", "OR (95% CI)", "P-value", "RR (95% CI)", "P-value"),
    caption = "Functional difficulty and 7-day PrEP adherence"
  )
```

| Model | OR (95% CI) | P-value | RR (95% CI) | P-value |
|:---|:---|---:|:---|---:|
| Per level (0-4) | 1.22 (0.71-2.13) | 0.466 | 1.12 (0.83-1.51) | 0.461 |
| Any difficulty (\>= 1) | 1.42 (0.42-5.30) | 0.578 | 1.24 (0.57-2.70) | 0.592 |
| Higher difficulty (\>= 2) | 1.69 (0.57-5.07) | 0.340 | 1.35 (0.74-2.45) | 0.332 |
| Per level, adjusted for PHQ-9 total | 1.60 (0.86-3.15) | 0.146 | 1.31 (0.96-1.77) | 0.089 |

Functional difficulty and 7-day PrEP adherence

### Summarizing Functional Difficulty and PrEP Adherence

Functional difficulty was not associated with PrEP adherence. Each
one-level increase in difficulty was associated with an OR of 1.22 (95%
CI: 0.71-2.13, p = 0.466) and an RR of 1.12 (95% CI: 0.83-1.51). Results
were similar when difficulty was dichotomised at any difficulty (OR =
1.42, 95% CI: 0.42-5.30) or at higher difficulty (OR = 1.69, 95% CI:
0.57-5.07), and after adjustment for age and education (OR = 1.18, 95%
CI: 0.68-2.08).

Unlike the symptom items, the estimates for functional difficulty were
consistently above 1. After accounting for the PHQ-9 total score, the
association moved further from the null (RR = 1.31, 95% CI: 0.96-1.77, p
= 0.089), and remained similar after additional adjustment for age and
education (RR = 1.28, 95% CI: 0.94-1.75, p = 0.110). This suggests that,
at a given level of depressive symptoms, participants reporting greater
functional impairment were, if anything, more likely to be adherent. One
possible explanation is that participants more affected by their
symptoms may be more engaged with health services. However, this was not
statistically significant, and only one participant reported the highest
level of difficulty.

# 5. PHQ-9 Total Score Models

The total score is scaled per 5 points, which matches the PHQ-9 severity
bands (5, 10, 15, 20). For comparison with Section 1, the same models
were also fitted for moderate-to-severe depressive symptom status
(`depressiveb`, PHQ-9 \>= 10). Each exposure was modeled with logistic
regression (OR) and modified Poisson regression (RR), unadjusted and
adjusted for age and education.

``` r
# exposures: continuous total score (per 5 points) and moderate-to-severe status (score >= 10)
exposure_models = list(
  "PHQ-9 total (per 5 points)" = c("phq_total_5"),
  "Moderate-to-severe symptoms (>= 10)" = c("depressiveb")
)

total_results =
  imap_dfr(exposure_models, \(exposure, exposure_name) {
    unadj_formula = reformulate(exposure, response = "adherence")
    adj_formula = reformulate(c(exposure, "under21", "educatb"), response = "adherence")

    bind_rows(
      glm(unadj_formula, data = phq_df, family = binomial(link = "logit")) |>
        tidy(conf.int = TRUE, exponentiate = TRUE) |>
        mutate(model = "Logistic (OR)", adjustment = "Unadjusted"),
      glm(adj_formula, data = phq_df, family = binomial(link = "logit")) |>
        tidy(conf.int = TRUE, exponentiate = TRUE) |>
        mutate(model = "Logistic (OR)", adjustment = "Adjusted (age, education)"),
      glm(unadj_formula, data = phq_df, family = poisson(link = "log")) |>
        tidy_modified_poisson() |>
        mutate(model = "Modified Poisson (RR)", adjustment = "Unadjusted"),
      glm(adj_formula, data = phq_df, family = poisson(link = "log")) |>
        tidy_modified_poisson() |>
        mutate(model = "Modified Poisson (RR)", adjustment = "Adjusted (age, education)")
    ) |>
      filter(term == exposure) |>
      mutate(exposure = exposure_name)
  })

total_results |>
  select(exposure, model, adjustment, estimate, conf.low, conf.high, p.value) |>
  knitr::kable(
    digits = 3,
    col.names = c("Exposure", "Model", "Adjustment", "Estimate",
                  "Lower 95% CI", "Upper 95% CI", "P-value"),
    caption = "PHQ-9 total score and moderate-to-severe status: unadjusted and adjusted associations with PrEP adherence"
  )
```

| Exposure | Model | Adjustment | Estimate | Lower 95% CI | Upper 95% CI | P-value |
|:---|:---|:---|---:|---:|---:|---:|
| PHQ-9 total (per 5 points) | Logistic (OR) | Unadjusted | 0.635 | 0.309 | 1.222 | 0.189 |
| PHQ-9 total (per 5 points) | Logistic (OR) | Adjusted (age, education) | 0.571 | 0.267 | 1.133 | 0.123 |
| PHQ-9 total (per 5 points) | Modified Poisson (RR) | Unadjusted | 0.765 | 0.524 | 1.116 | 0.165 |
| PHQ-9 total (per 5 points) | Modified Poisson (RR) | Adjusted (age, education) | 0.723 | 0.481 | 1.088 | 0.120 |
| Moderate-to-severe symptoms (\>= 10) | Logistic (OR) | Unadjusted | 0.409 | 0.056 | 1.981 | 0.302 |
| Moderate-to-severe symptoms (\>= 10) | Logistic (OR) | Adjusted (age, education) | 0.355 | 0.047 | 1.788 | 0.244 |
| Moderate-to-severe symptoms (\>= 10) | Modified Poisson (RR) | Unadjusted | 0.557 | 0.161 | 1.923 | 0.355 |
| Moderate-to-severe symptoms (\>= 10) | Modified Poisson (RR) | Adjusted (age, education) | 0.517 | 0.144 | 1.862 | 0.313 |

PHQ-9 total score and moderate-to-severe status: unadjusted and adjusted
associations with PrEP adherence

``` r
# forest plot of total score and status estimates
total_results |>
  mutate(
    label = paste0(exposure, "\n", adjustment),
    label = fct_rev(fct_inorder(label))
  ) |>
  ggplot(aes(x = estimate, y = label, colour = model)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.3,
    orientation = "y",
    position = position_dodge(width = 0.6)
  ) +
  geom_point(size = 2.5, position = position_dodge(width = 0.6)) +
  scale_x_log10() +
  labs(
    title = "PHQ-9 Total Score, Depressive Symptom Status and PrEP Adherence",
    x = "Estimate (log scale)",
    y = NULL,
    colour = NULL
  ) +
  theme(plot.title.position = "plot")
```

<img src="scores_PrEP_files/figure-gfm/total_score_models-1.png" alt="" width="90%" />

``` r
# Fisher's exact test for moderate-to-severe status (replicating Ouma et al., 2025)
dep_adh_table =
  phq_df |>
  with(table(depressiveb, adherence))

dep_adh_table
```

    ##            adherence
    ## depressiveb  0  1
    ##           0 27 22
    ##           1  6  2

``` r
fisher.test(dep_adh_table) |>
  tidy()
```

    ## # A tibble: 1 × 6
    ##   estimate p.value conf.low conf.high method                         alternative
    ##      <dbl>   <dbl>    <dbl>     <dbl> <chr>                          <chr>      
    ## 1    0.415   0.446   0.0374      2.63 Fisher's Exact Test for Count… two.sided

### Summarizing the Total Score and Depressive Symptom Status Models

Higher PHQ-9 total scores were associated with lower PrEP adherence,
although this association was not statistically significant. Each
5-point increase in total score was associated with an OR of 0.64 (95%
CI: 0.31-1.22, p = 0.189) unadjusted and 0.57 (95% CI: 0.27-1.13, p =
0.123) after adjustment for age and education. The corresponding risk
ratios were 0.77 (95% CI: 0.52-1.12) and 0.72 (95% CI: 0.48-1.09),
indicating an estimated 23-28% lower probability of adherence per
5-point increase.

The models for moderate-to-severe depressive symptom status reproduced
Section 1 (unadjusted OR = 0.41, 95% CI: 0.06-1.98; adjusted OR = 0.35,
95% CI: 0.05-1.79). The corresponding risk ratios were 0.56 (95% CI:
0.16-1.92) unadjusted and 0.52 (95% CI: 0.14-1.86) adjusted: 25.0% (2 of
8) of participants with moderate-to-severe symptoms were adherent,
compared with 44.9% (22 of 49) of those without.

Fisher’s exact test gave the same conclusion as the published study (p =
0.446 here versus p = 0.44 in Ouma et al., 2025). Moderate-to-severe
symptoms were reported by 18.2% of non-adherent and 8.3% of adherent
participants, close to the published 18.5% and 8.0%; the small
difference reflects the exclusion of participant 50-008.

The forest plot shows that every estimate fell below 1, but every
confidence interval crossed 1. Using the continuous total score produced
much narrower confidence intervals than the binary status (RR 95% CI
width 0.52-1.12 vs. 0.16-1.92), because it uses information from all 57
participants rather than contrasting only the 8 participants above the
cut-off with everyone else. The continuous score therefore provides a
more precise, but still inconclusive, estimate of the same inverse
association.

# 6. Variation Across Individual-Level Characteristics (Effect Modification)

For each third variable, we fit (1) a model with the PHQ-9 total score
and the third variable, and (2) a model that adds their interaction. A
likelihood ratio test (LRT) compares the two models. We also report the
stratum-specific odds ratio for the PHQ-9 total score in each subgroup.

``` r
# candidate effect modifiers with reasonable cell sizes
modifiers = c(
  under21 = "Age < 21",
  educatb = "Education",
  marital = "Marital status",
  salaried = "Salaried employment",
  partner_age = "Partner age",
  multiple_partners = "Multiple partners",
  ipv_past_month = "Intimate partner violence"
)

em_results =
  map_dfr(names(modifiers), \(v) {
    d =
      phq_df |>
      filter(!is.na(.data[[v]])) |>
      mutate(
        modifier = as.character(.data[[v]]),
        modifier = recode(modifier, "0" = "No", "1" = "Yes")
      )

    main_model = glm(adherence ~ phq_total_5 + modifier, data = d, family = binomial)
    int_model = glm(adherence ~ phq_total_5 * modifier, data = d, family = binomial)
    p_int = anova(main_model, int_model, test = "LRT")$`Pr(>Chi)`[2]

    d |>
      group_by(modifier) |>
      group_modify(\(s, key) {
        glm(adherence ~ phq_total_5, data = s, family = binomial) |>
          tidy(conf.int = TRUE, exponentiate = TRUE) |>
          filter(term == "phq_total_5") |>
          mutate(n = nrow(s), n_adherent = sum(s$adherence))
      }) |>
      ungroup() |>
      mutate(variable = modifiers[[v]], p_interaction = p_int)
  })

# Holm correction across the seven interaction tests
em_results =
  em_results |>
  left_join(
    em_results |>
      distinct(variable, p_interaction) |>
      mutate(p_interaction_holm = p.adjust(p_interaction, method = "holm")),
    by = c("variable", "p_interaction")
  )

em_results |>
  select(variable, modifier, n, n_adherent, estimate, conf.low, conf.high, p_interaction, p_interaction_holm) |>
  knitr::kable(
    digits = 3,
    col.names = c("Characteristic", "Subgroup", "n", "Adherent", "OR (per 5 points)",
                  "Lower 95% CI", "Upper 95% CI", "Interaction p (LRT)", "Holm p"),
    caption = "Stratum-specific associations between PHQ-9 total score and PrEP adherence"
  )
```

| Characteristic | Subgroup | n | Adherent | OR (per 5 points) | Lower 95% CI | Upper 95% CI | Interaction p (LRT) | Holm p |
|:---|:---|---:|---:|---:|---:|---:|---:|---:|
| Age \< 21 | FALSE | 33 | 15 | 0.295 | 0.081 | 0.794 | 0.043 | 0.304 |
| Age \< 21 | TRUE | 24 | 9 | 1.390 | 0.458 | 4.419 | 0.043 | 0.304 |
| Education | post_primary | 44 | 19 | 0.711 | 0.329 | 1.441 | 0.381 | 1.000 |
| Education | primary | 13 | 5 | 0.301 | 0.035 | 1.677 | 0.381 | 1.000 |
| Marital status | married | 15 | 7 | 0.480 | 0.060 | 2.970 | 0.743 | 1.000 |
| Marital status | single | 42 | 17 | 0.670 | 0.307 | 1.354 | 0.743 | 1.000 |
| Salaried employment | No | 34 | 15 | 0.482 | 0.163 | 1.261 | 0.435 | 1.000 |
| Salaried employment | Yes | 23 | 9 | 0.828 | 0.306 | 2.044 | 0.435 | 1.000 |
| Partner age | \<25 years | 30 | 14 | 0.538 | 0.209 | 1.210 | 0.727 | 1.000 |
| Partner age | ≥25 years | 27 | 10 | 0.703 | 0.195 | 2.379 | 0.727 | 1.000 |
| Multiple partners | No | 44 | 20 | 0.556 | 0.241 | 1.156 | 0.453 | 1.000 |
| Multiple partners | Yes | 13 | 4 | 1.096 | 0.208 | 6.007 | 0.453 | 1.000 |
| Intimate partner violence | No | 48 | 21 | 0.547 | 0.238 | 1.135 | 0.366 | 1.000 |
| Intimate partner violence | Yes | 9 | 3 | 1.267 | 0.229 | 8.107 | 0.366 | 1.000 |

Stratum-specific associations between PHQ-9 total score and PrEP
adherence

``` r
# forest plot of stratum-specific odds ratios
em_results |>
  mutate(
    label = paste0(variable, ": ", modifier, " (n = ", n, ")"),
    label = fct_rev(fct_inorder(label))
  ) |>
  ggplot(aes(x = estimate, y = label, colour = variable)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.2, orientation = "y") +
  geom_point(size = 3) +
  scale_x_log10() +
  labs(
    title = "PHQ-9 Total Score and PrEP Adherence by Subgroup",
    x = "Odds Ratio per 5-point Increase (log scale)",
    y = NULL
  ) +
  theme(
    legend.position = "none",
    plot.title.position = "plot"
  )
```

<img src="scores_PrEP_files/figure-gfm/effect_modification-1.png" alt="" width="90%" />

### Summarizing Effect Modification

Age was the only characteristic for which the association between PHQ-9
total score and adherence differed significantly (interaction LRT p =
0.043). Among participants aged 21 and older (n = 33), each 5-point
increase in PHQ-9 total score was associated with substantially lower
odds of adherence (OR = 0.30, 95% CI: 0.08-0.79). Among participants
under 21 (n = 24), there was no clear association (OR = 1.39, 95% CI:
0.46-4.42). However, after Holm correction for the seven characteristics
tested, this interaction was no longer statistically significant (Holm p
= 0.304).

There was no evidence that the association differed by education (p =
0.381), marital status (p = 0.743), salaried employment (p = 0.435),
partner age (p = 0.727), multiple partners (p = 0.453) or IPV (p =
0.366). In most subgroups, the stratum-specific odds ratio was below 1,
consistent with the overall inverse association. The exceptions were
participants reporting multiple partners (OR = 1.10, n = 13) and IPV (OR
= 1.27, n = 9), both very small subgroups with wide confidence
intervals.

## 6.1 Age as an Effect Modifier

``` r
# interaction model for age
age_int_model =
  glm(adherence ~ phq_total_5 * under21, data = phq_df, family = binomial(link = "logit"))

age_int_model |>
  tidy(conf.int = TRUE, exponentiate = TRUE) |>
  knitr::kable(digits = 3, caption = "PHQ-9 total score x age interaction model")
```

| term | estimate | std.error | statistic | p.value | conf.low | conf.high |
|:---|---:|---:|---:|---:|---:|---:|
| (Intercept) | 3.386 | 0.725 | 1.682 | 0.093 | 0.894 | 16.352 |
| phq_total_5 | 0.295 | 0.569 | -2.145 | 0.032 | 0.081 | 0.794 |
| under21TRUE | 0.134 | 0.970 | -2.070 | 0.038 | 0.018 | 0.829 |
| phq_total_5:under21TRUE | 4.713 | 0.800 | 1.937 | 0.053 | 1.046 | 25.309 |

PHQ-9 total score x age interaction model

``` r
# interaction model additionally adjusted for education
glm(adherence ~ phq_total_5 * under21 + educatb, data = phq_df, family = binomial(link = "logit")) |>
  tidy(conf.int = TRUE, exponentiate = TRUE) |>
  knitr::kable(digits = 3, caption = "PHQ-9 total score x age interaction model, adjusted for education")
```

| term | estimate | std.error | statistic | p.value | conf.low | conf.high |
|:---|---:|---:|---:|---:|---:|---:|
| (Intercept) | 3.686 | 0.751 | 1.736 | 0.083 | 0.921 | 18.658 |
| phq_total_5 | 0.294 | 0.564 | -2.172 | 0.030 | 0.082 | 0.786 |
| under21TRUE | 0.133 | 0.971 | -2.074 | 0.038 | 0.017 | 0.825 |
| educatbprimary | 0.741 | 0.683 | -0.439 | 0.661 | 0.182 | 2.773 |
| phq_total_5:under21TRUE | 4.638 | 0.798 | 1.922 | 0.055 | 1.030 | 24.777 |

PHQ-9 total score x age interaction model, adjusted for education

``` r
# stratum-specific risk ratios by age group (modified Poisson)
phq_df |>
  mutate(age_group = if_else(under21, "Under 21", "21 and older")) |>
  group_by(age_group) |>
  group_modify(\(s, key) {
    glm(adherence ~ phq_total_5, data = s, family = poisson(link = "log")) |>
      tidy_modified_poisson() |>
      filter(term == "phq_total_5") |>
      mutate(n = nrow(s), n_adherent = sum(s$adherence))
  }) |>
  ungroup() |>
  select(age_group, n, n_adherent, estimate, conf.low, conf.high, p.value) |>
  knitr::kable(
    digits = 3,
    col.names = c("Age group", "n", "Adherent", "RR (per 5 points)",
                  "Lower 95% CI", "Upper 95% CI", "P-value"),
    caption = "Stratum-specific risk ratios for PHQ-9 total score by age group"
  )
```

| Age group    |   n | Adherent | RR (per 5 points) | Lower 95% CI | Upper 95% CI | P-value |
|:-------------|----:|---------:|------------------:|-------------:|-------------:|--------:|
| 21 and older |  33 |       15 |             0.526 |        0.320 |        0.864 |   0.011 |
| Under 21     |  24 |        9 |             1.223 |        0.635 |        2.358 |   0.547 |

Stratum-specific risk ratios for PHQ-9 total score by age group

``` r
# predicted probability of adherence across PHQ-9 total score by age group
expand_grid(
  phq_total = 0:16,
  under21 = c(FALSE, TRUE)
) |>
  mutate(phq_total_5 = phq_total / 5) |>
  mutate(pred = predict(age_int_model, newdata = pick(everything()), type = "response")) |>
  mutate(age_group = if_else(under21, "Under 21", "21 and older")) |>
  ggplot(aes(x = phq_total, y = pred, colour = age_group)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  labs(
    title = "Predicted PrEP Adherence by PHQ-9 Total Score and Age",
    x = "PHQ-9 total score",
    y = "Predicted probability of adherence",
    colour = "Age group"
  )
```

<img src="scores_PrEP_files/figure-gfm/age_interaction-1.png" alt="" width="90%" />

### Summarizing Age as an Effect Modifier

The interaction model estimated that the association between PHQ-9 total
score and adherence was weaker among participants under 21 than among
those aged 21 and older (interaction OR = 4.71, 95% CI: 1.05-25.31, Wald
p = 0.053). Additional adjustment for education did not change this
estimate (interaction OR = 4.64, 95% CI: 1.03-24.78, p = 0.055), so the
age difference was not explained by differences in education.

Modified Poisson regression gave the same pattern. Among participants
aged 21 and older, each 5-point increase in PHQ-9 total score was
associated with a 47% lower probability of adherence (RR = 0.53, 95% CI:
0.32-0.86, p = 0.011). Among participants under 21, there was no clear
association (RR = 1.22, 95% CI: 0.64-2.36, p = 0.547). The predicted
probability plot illustrates this difference: predicted adherence falls
steeply with increasing PHQ-9 score among older participants but stays
roughly flat among younger participants.

This finding should be treated as exploratory. It was one of seven
interactions tested and did not survive Holm correction; it rests on 33
and 24 participants; and scores among participants under 21 only ranged
from 0 to 12, so the predicted curves at higher scores are
extrapolations. It is nonetheless a plausible hypothesis for larger
studies, given that Ouma et al. (2025) note that younger and older girls
and women in Western Kenya have different HIV risk profiles and PrEP
adherence patterns.

# 7. Limitations

1.  **Small analytical sample:** The analysis included 57 PrEP users, of
    whom 24 were adherent and 8 had moderate-to-severe depressive
    symptoms. This limits statistical power, produces wide confidence
    intervals, and restricts the number of covariates and interactions
    that can be reliably estimated. The published study did not model
    adherence for this reason.

2.  **Multiple comparisons:** Ten item-level questions, several
    functional difficulty models and seven interactions were tested.
    Holm correction was applied within each set of tests, but the large
    number of analyses increases the chance that any single borderline
    result, such as the adjusted association for tiredness or the age
    interaction, reflects chance.

3.  **Measurement differences across time frames:** Depressive symptoms
    referred to the past 2 weeks, past-year depression to the past 12
    months, and adherence to the past 7 days. Adherence was
    self-reported and may be affected by recall and social desirability
    bias.

4.  **Selection and data-quality issues:** Adherence was only measured
    among PrEP users, so the findings do not apply to non-users. Two
    participants with inconsistent PrEP use and adherence records were
    excluded.

5.  **Residual confounding:** Adjusted models only accounted for age and
    education. Other factors, such as HIV risk perception, partner HIV
    status or transactional sex, may confound the association but could
    not be added without making the models unstable.

6.  **Cross-sectional design:** Depressive symptoms and adherence were
    measured at the same visit, so the direction of the association
    cannot be established.

# 8. Conclusion

This analysis extended the examination of how moderate-to-severe
depressive symptom status is associated with PrEP adherence in the past
7 days by looking at individual PHQ-9 symptoms, the continuous total
score, functional difficulty and variation across participant
characteristics.

Across every way of measuring depressive symptoms, the estimates pointed
in the same direction: more depressive symptoms were associated with
lower PrEP adherence. Adherence fell from 48.1% among participants with
minimal symptoms to 0% among the two with moderately severe symptoms.
Each 5-point increase in PHQ-9 score was associated with an estimated
23-28% lower probability of adherence, and the strongest item-level
associations involved somatic symptoms, particularly tiredness or little
energy (adjusted RR = 0.66, 95% CI: 0.41-1.05). None of these
associations was statistically significant, and adjustment for age and
education did not materially change them.

The association appeared to be concentrated among participants aged 21
and older (RR = 0.53 per 5 points, 95% CI: 0.32-0.86), but this
interaction did not survive correction for multiple testing. Functional
difficulty showed no clear association with adherence.

These findings are consistent with Ouma et al. (2025) and with the EDA
Section 1 results: there is a consistent but statistically inconclusive
inverse relationship between depressive symptoms and PrEP adherence.
Larger studies with objective adherence measures are needed to determine
whether specific symptoms, such as fatigue, or specific groups, such as
older AGYW, should be prioritised for mental health support within PrEP
programmes.
