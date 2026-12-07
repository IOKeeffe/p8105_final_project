HIV Risk Exposures and Seven-Day PrEP Adherence
================
Ian O’Keeffe
2026-12-05

# 1. Analytical Sample

We measured whether various HIV risk exposures were associated with 7
day PrEP adherence among participants who reported having used PrEP
since their previous visit. Adherence is defined as having used PrEP for
at least five out of the past seven days. 58 participants reported PrEP
use. Of these, 33 fell below the threshold and 24 met the threshold.
There was 1 missing adherence response, which was excluded from the
analysis.

``` r
prep_df |>
  filter(prep_use == 1L) |>
  mutate(
    adherence_status = case_when(
      adherence_7d == 1L ~ "Met threshold",
      adherence_7d == 0L ~ "Below threshold",
      is.na(adherence_7d) ~ "Missing response"
    ),
    adherence_status = factor(
      adherence_status,
      levels = c("Met threshold", "Below threshold", "Missing response")
    )
  ) |>
  count(adherence_status) |>
  ggplot(aes(x = adherence_status, y = n)) +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_text(aes(label = n), vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Seven-day adherence among reported PrEP users",
    x = NULL,
    y = "Participants",
    caption = "Adherence threshold was PrEP use on at least 5 of the past 7 days."
  ) +
  theme_minimal(base_size = 12)
```

![](other_risks_files/figure-gfm/create%20summary%20histogram-1.png)<!-- -->

# 2. Descriptive Analysis

## 2.1 Adherence by HIV Risk Exposure

We pivot the exposure columns longer to easily compare.

``` r
exposure_vars <- c(
  "transactional_sex",
  "condomless_last_sex",
  "multiple_partners",
  "partner_age",
  "partner_hiv_positive",
  "perceived_hiv_risk",
  "pep_past_month",
  "sti_past_month",
  "ipv_past_month"
)

adherence_by_exposure <- prep_adherence |>
  select(adherence_7d, all_of(exposure_vars)) |>
  pivot_longer(
    cols = all_of(exposure_vars),
    names_to = "exposure",
    values_to = "response",
    values_transform = list(response = as.character)
  ) |>
  drop_na(response) |>
  group_by(exposure, response) |>
  summarize(
    n = n(),
    n_adherent = sum(adherence_7d),
    prop_adherent = mean(adherence_7d),
    .groups = "drop"
  )
```

## 2.2 Adherence Proportions and 95% Confidence Intervals

We make a group of plots to examine the relationship between prep use
and various exposures.

``` r
adherence_plot_data <- adherence_by_exposure |>
  mutate(
    ci = map2(n_adherent, n, \(events, total) {
      binom.test(events, total) |>
        broom::tidy() |>
        select(conf.low, conf.high)
    }),
    response_label = case_when(
      exposure == "condomless_last_sex" & response == "0" ~ "Used a condom",
      exposure == "condomless_last_sex" & response == "1" ~ "Condomless",
      response == "0" ~ "No",
      response == "1" ~ "Yes",
      TRUE ~ str_to_sentence(response)
    ),
    group_label = str_c(response_label, " (", n_adherent, "/", n, ")"),
    exposure_label = str_to_sentence(str_replace_all(exposure, "_", " "))
  ) |>
  unnest(ci)

ggplot(adherence_plot_data, aes(x = prop_adherent, y = group_label)) +
  geom_segment(
    aes(x = conf.low, xend = conf.high, yend = group_label),
    color = "grey"
  ) +
  geom_point(size = 2.5, color = "blue") +
  facet_wrap(
    vars(exposure_label),
    scales = "free_y",
    ncol = 2
  ) +
  scale_x_continuous(
    labels = scales::label_percent(),
    breaks = seq(0, 1, by = 0.25)
  ) +
  labs(
    x = "Met seven-day PrEP adherence threshold",
    y = NULL,
    caption = "Lines show exact 95% binomial confidence intervals."
  ) +
  theme_minimal()
```

![](other_risks_files/figure-gfm/create%20adherence%20plots-1.png)<!-- -->
The largest difference was by reported transactional sex, although the
95% confidence interval extends to close to 50%. Adherence was lower
among those who reported an STI diagnoses compared to those who did not.

# 3. Fisher’s Exact Tests

## 3.1 Transactional Sex and PrEP Adherence

``` r
tx_chart = prep_adherence |>
  group_by(transactional_sex) |>
  summarize(
    n = n(),
    n_adherent = sum(adherence_7d),
    pct_adherent = round(100 * mean(adherence_7d), 1),
    .groups = "drop"
  )

knitr::kable(tx_chart)
```

| transactional_sex |   n | n_adherent | pct_adherent |
|------------------:|----:|-----------:|-------------:|
|                 0 |  51 |         24 |         47.1 |
|                 1 |   6 |          0 |          0.0 |

Among participants who reported PrEP use and had a recorded adherence
outcome, 0 of 6 who reported transactional sex met the seven day
adherence threshold, compared to 24 / 51 (47.1%) who did not report
transactional sex.

## 3.2 Tests Across Exposures and Holm Adjustment

We use Fisher’s exact test because several exposure groups were small.
We also run the test against the other exposure groups, including a Holm
adjustment to account for type 1 error.

``` r
fisher_p <- function(exposure, data) {
  data |>
    select(all_of(exposure), adherence_7d) |>
    table() |>
    fisher.test() |>
    broom::tidy() |>
    pull(p.value)
}

fisher_results <- tibble(exposure = exposure_vars) |>
  mutate(
    p_value = purrr::map_dbl(exposure, fisher_p, data = prep_adherence),
    p_holm = p.adjust(p_value, method = "holm")
  ) |>
  arrange(p_value)

tx_p <- fisher_results |>
  filter(exposure == "transactional_sex") |>
  pull(p_value)

fisher_results |>
  transmute(
    Exposure = str_to_sentence(str_replace_all(exposure, "_", " ")),
    `Unadjusted p-value` = p_value,
    `Holm-adjusted p-value` = p_holm
  ) |>
  knitr::kable(digits = 3)
```

| Exposure             | Unadjusted p-value | Holm-adjusted p-value |
|:---------------------|-------------------:|----------------------:|
| Transactional sex    |              0.034 |                 0.308 |
| Sti past month       |              0.204 |                 1.000 |
| Multiple partners    |              0.524 |                 1.000 |
| Condomless last sex  |              0.585 |                 1.000 |
| Partner age          |              0.593 |                 1.000 |
| Ipv past month       |              0.720 |                 1.000 |
| Partner hiv positive |              0.781 |                 1.000 |
| Perceived hiv risk   |              0.846 |                 1.000 |
| Pep past month       |              1.000 |                 1.000 |

The unadjusted Fisher’s test gives us an unadjusted p-value of
0.0342305, for transactional sex, the only statistically significant
outcome. After performing a Holm adjustment to account for this, none of
the risk factors are statistically significant after this adjustment.
