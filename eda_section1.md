DS Final Project EDA Section 1
================

# 1. Data Preparation and Inspection

## 1.1 Loading and Inspecting the CSV Data

``` r
# loading the CSV data
kenya_df = load_kenya_df()

# examining the dataset's dimensions
dim(kenya_df)
```

    ## [1] 300  31

``` r
# examining dataset
glimpse(kenya_df)
```

    ## Rows: 300
    ## Columns: 31
    ## $ pt_id             <chr> "50-001", "50-002", "50-003", "50-004", "50-005", "50-006", "50-007", "50-00…
    ## $ ever_preg         <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 0…
    ## $ phq_1             <dbl> 0, 0, 0, 0, 0, 3, 0, 1, 2, 0, 2, 1, 0, 0, 0, 1, 0, 2, 3, 3, 2, 2, 0, 1, 1, 2…
    ## $ phq_2             <dbl> 0, 0, 0, 0, 0, 0, 2, 1, 0, 1, 2, 1, 0, 0, 2, 1, 0, 1, 1, 0, 3, 2, 1, 0, 3, 1…
    ## $ phq_3             <dbl> 0, 0, 0, 2, 0, 1, 0, 0, 2, 1, 3, 0, 3, 0, 1, 0, 1, 2, 3, 2, 1, 2, 0, 0, 0, 3…
    ## $ phq_4             <dbl> 0, 3, 1, 0, 0, 2, 0, 1, 0, 0, 2, 1, 0, 0, 0, 0, 0, 1, 3, 2, 3, 3, 0, 0, 0, 2…
    ## $ phq_5             <dbl> 0, 1, 0, 0, 0, 2, 0, 0, 0, 0, 2, 1, 2, 0, 1, 0, 0, 2, 1, 0, 2, 1, 0, 0, 0, 1…
    ## $ phq_6             <dbl> 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 3, 0, 0, 1, 0, 1…
    ## $ phq_7             <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 3, 1, 0, 0, 0, 0, 0, 0…
    ## $ phq_8             <dbl> 1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0, 3, 0, 3, 0, 0, 0, 0, 0…
    ## $ phq_9             <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 3, 1, 0, 0, 0, 0…
    ## $ phq_10            <dbl> 0, 0, 1, 1, 1, 0, 0, 1, 1, 1, 1, 1, 0, 1, 0, 1, 1, 1, 1, 0, 1, 1, 0, 1, 1, 0…
    ## $ phq_11            <dbl> 1, 1, 1, 1, 2, 2, 1, 2, 2, 1, 2, 2, 2, 2, 1, 2, 2, 3, 3, 4, 4, 3, 1, 2, 2, 2…
    ## $ under21           <lgl> FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, F…
    ## $ educatb           <chr> "primary", "post_primary", "post_primary", "primary", "post_primary", "post_…
    ## $ marital           <chr> "single", "married", "married", "married", "single", "single", "single", "ma…
    ## $ salaried          <chr> "No", "Yes", "No", "Yes", "Yes", "No", "No", "Yes", "Yes", "No", "No", "No",…
    ## $ student           <chr> "No", "No", "No", "No", "No", "No", "No", "No", "No", "Yes", "No", "No", "No…
    ## $ parityf           <chr> "Once", "More than Once", "Once", "Once", "Once", "More than Once", "Once", …
    ## $ risk              <chr> "Dont Know", "low", "low", "low", "low", "low", "low", "low", "high", "low",…
    ## $ mult_partners     <chr> "Yes", "NO", "Yes", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "N…
    ## $ ptner_age         <chr> "<25 years", "≥25 years", "≥25 years", "≥25 years", "≥25 years", "<25 years"…
    ## $ partner_positivef <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "Not sure", "NO", "NO", "Not…
    ## $ condomlessf       <chr> "NO", "YES", "YES", "NO", "YES", "YES", "YES", "YES", "YES", "YES", "NO", "Y…
    ## $ pepf              <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"…
    ## $ stif              <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"…
    ## $ ipvf              <chr> "NO", "NO", "NO", "NO", "YES", "NO", "NO", "YES", "NO", "NO", "NO", "NO", "N…
    ## $ trans_sexf        <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"…
    ## $ prep_usef         <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "YES", "YES", "N…
    ## $ depressiveb       <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1, 1, 0, 0, 0, 1…
    ## $ adherenceb        <chr> NA, NA, NA, NA, NA, NA, NA, "Yes", NA, NA, "No", "Yes", NA, "Yes", NA, NA, N…

## 1.2 Summarizing the Dataset

The dataset comprised 300 participants and 31 variables. Variables
included pt_id, ever_preg, phq_1, phq_2, phq_3, phq_4, phq_5, phq_6,
phq_7, phq_8, phq_9, phq_10, phq_11, under21, educatb, marital,
salaried, student, parityf, risk, mult_partners, ptner_age,
partner_positivef, condomlessf, pepf, stif, ipvf, trans_sexf, prep_usef,
depressiveb, adherenceb. The primary exposure variable, `depressiveb`,
was stored as numeric, and the outcome variable, `adherenceb`, was
stored as character. These variables will be examined further to assess
their distributions, completeness, and suitability for subsequent
statistical analyses.

# 2. Descriptive Analysis

## 2.1 Examining Depression and PrEP Adherence Distributions

``` r
# examining moderate-to-severe depression and PrEP adherence statuses
kenya_df |>
  select(depressiveb, adherenceb) |>
  mutate(
    across(everything(), as.character)
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "category"
  ) |>
  filter(!is.na(category)) |>
  count(variable, category) |>
  group_by(variable) |>
  mutate(
    percentage = n / sum(n) * 100
  ) |>
  ungroup()
```

    ## # A tibble: 4 × 4
    ##   variable    category     n percentage
    ##   <chr>       <chr>    <int>      <dbl>
    ## 1 adherenceb  No          33       56.9
    ## 2 adherenceb  Yes         25       43.1
    ## 3 depressiveb 0          257       85.7
    ## 4 depressiveb 1           43       14.3

``` r
# examining depression status by PrEP adherence status
kenya_df |>
  count(depressiveb, adherenceb) |>
  group_by(depressiveb) |>
  mutate(
    percentage = n / sum(n) * 100
  ) |>
  ungroup()
```

    ## # A tibble: 6 × 4
    ##   depressiveb adherenceb     n percentage
    ##         <dbl> <chr>      <int>      <dbl>
    ## 1           0 No            27      10.5 
    ## 2           0 Yes           23       8.95
    ## 3           0 <NA>         207      80.5 
    ## 4           1 No             6      14.0 
    ## 5           1 Yes            2       4.65
    ## 6           1 <NA>          35      81.4

## 2.2 Summarizing the Depression and PrEP Adherence Distributions

Among the 300 participants in this cross-sectional study, 14.3% (n = 43)
met the threshold for moderate-to-severe depressive symptom status
(`depressiveb`; PHQ-9 ≥ 10 vs. \< 10), while 85.7% (n = 257) did not.
Fifty eight of these participants reported that PrEP adherence
information was available to them. Of those, 43.1% (n = 25) were
classified as adherent to PrEP (`adherenceb`) and 56.9% (n = 33) as
non-adherent.

When stratified by moderate-to-severe depressive symptom status, 46% of
participants without moderate-to-severe depressive symptoms were PrEP
adherent, compared with 25% of those with moderate-to-severe depressive
symptoms.

Although previous literature links depressive symptoms to decreased HIV
treatment adherence (citations), our analysis found no clear
relationship between moderate-to-severe depressive symptom status and
past-7-day oral PrEP adherence. Only 8 participants with
moderate-to-severe depressive symptoms had available adherence
information about PrEP, limiting the precision of this comparison.

## 2.3 Examining Missingness and PrEP Use

``` r
# examining missingness across `depressiveb` and `adherenceb` variables
kenya_df |>
  summarize(
    missing_depression = sum(is.na(depressiveb)),
    missing_adherence = sum(is.na(adherenceb))
  )
```

    ## # A tibble: 1 × 2
    ##   missing_depression missing_adherence
    ##                <int>             <int>
    ## 1                  0               242

``` r
# examining PrEP use status
kenya_df |>
  count(prep_usef) |>
  mutate(
    percentage = n / sum(n) * 100
  )
```

    ## # A tibble: 2 × 3
    ##   prep_usef     n percentage
    ##   <chr>     <int>      <dbl>
    ## 1 NO          242       80.7
    ## 2 YES          58       19.3

``` r
# examining PrEP use by adherence status
kenya_df |>
  count(prep_usef, adherenceb)
```

    ## # A tibble: 5 × 3
    ##   prep_usef adherenceb     n
    ##   <chr>     <chr>      <int>
    ## 1 NO        Yes            1
    ## 2 NO        <NA>         241
    ## 3 YES       No            33
    ## 4 YES       Yes           24
    ## 5 YES       <NA>           1

## 2.4 Summarizing Missingness and PrEP Use

There were no missing observations for `depressiveb`, whereas
`adherenceb` had 242 missing observations (80.7%). Regarding PrEP use,
19.3% (n = 58) of participants reported using PrEP, while 80.7% (n =
242) reported not using PrEP.

The cross-tabulation of PrEP use and adherence revealed that 57
participants reporting PrEP use had available adherence information, of
whom 42.1% (n = 24) were adherent and 57.9% (n = 33) were non-adherent.
Among participants reporting no PrEP use, 241 had missing adherence
information, while one was classified as adherent.

These findings suggest that PrEP adherence information was primarily
available among participants reporting PrEP use. Two observations were
inconsistent with this notion: one participant reported no PrEP use but
was classified as adherent, while another reported PrEP use but had
missing adherence information. These observations will be considered
when defining the analytic sample for the regression model.

# 3. Analytic Sample and Statistical Modeling

## 3.1 Preparing the Analytic Sample

``` r
# defining the analytical sample
prep_analysis_df =
  kenya_df |>
  filter(
    prep_usef == "YES",
    !is.na(adherenceb),
    !is.na(depressiveb)
  ) |>
  mutate(
    adherence = case_when(
      adherenceb == "Yes" ~ 1,
      adherenceb == "No" ~ 0
    )
  )

# examining analytical sample dimensions
dim(prep_analysis_df)
```

    ## [1] 57 32

``` r
# examining depression and adherence distributions
prep_analysis_df |>
  count(depressiveb, adherence)
```

    ## # A tibble: 4 × 3
    ##   depressiveb adherence     n
    ##         <dbl>     <dbl> <int>
    ## 1           0         0    27
    ## 2           0         1    22
    ## 3           1         0     6
    ## 4           1         1     2

## 3.2 Summarizing the Analytic Sample

The analytic sample comprised 57 participants who reported PrEP use and
had complete information on moderate-to-severe depressive symptom status
and PrEP adherence. Of these, 49 did not have moderate-to-severe
depressive symptoms, while 8 did. Overall, 24 participants were
classified as adherent and 33 as non-adherent.

When stratified by moderate-to-severe depressive symptom status, 44.9%
of participants without moderate-to-severe depressive symptoms were
adherent, compared with 25% of participants with moderate-to-severe
depressive symptoms. Although the adherence percentage appears lower
among those with moderator-to-severe depressive symptoms, only 8
participants were were included in this status and no meaningful
relationship between depressive symptoms status and PrEP adherence.

## 3.3 Fitting the Unadjusted Logistic Regression

``` r
# fitting the unadjusted logistic regression model
unadjusted_model =
  glm(
    adherence ~ depressiveb,
    data = prep_analysis_df,
    family = binomial(link = "logit")
  )

# examining model results
summary(unadjusted_model)
```

    ## 
    ## Call:
    ## glm(formula = adherence ~ depressiveb, family = binomial(link = "logit"), 
    ##     data = prep_analysis_df)
    ## 
    ## Coefficients:
    ##             Estimate Std. Error z value Pr(>|z|)
    ## (Intercept)  -0.2048     0.2872  -0.713    0.476
    ## depressiveb  -0.8938     0.8655  -1.033    0.302
    ## 
    ## (Dispersion parameter for binomial family taken to be 1)
    ## 
    ##     Null deviance: 77.592  on 56  degrees of freedom
    ## Residual deviance: 76.415  on 55  degrees of freedom
    ## AIC: 80.415
    ## 
    ## Number of Fisher Scoring iterations: 4

## 3.4 Summarizing the Unadjusted Logistic Regression

The unadjusted logistic regression examined the association between
moderate-to-severe depressive symptoms and PrEP adherence among
participants reporting PrEP use. The estimated regression coefficient
for depressive symptom status was negative (β = −0.894), indicating
lower estimated log-odds of adherence among participants of this status
compared to those not of that status.

The association was not statistically significant (p = 0.302), providing
insufficient evidence of an association between moderate-to-severe
depressive symptoms symptom status and PrEP adherence. The large
standard error (SE = 0.866) also indicates considerable uncertainty
around the estimate. In this instance, we fail to reject the null
hypothesis since the p-value is greater than 0.05.

## 3.5 Estimating the Odds Ratio and 95% Confidence Interval

``` r
# calculating odds ratios and 95% confidence intervals
unadjusted_model |>
  tidy(
    conf.int = TRUE,
    exponentiate = TRUE
  ) |>
  filter(term == "depressiveb")
```

    ## # A tibble: 1 × 7
    ##   term        estimate std.error statistic p.value conf.low conf.high
    ##   <chr>          <dbl>     <dbl>     <dbl>   <dbl>    <dbl>     <dbl>
    ## 1 depressiveb    0.409     0.866     -1.03   0.302   0.0561      1.98

## 3.6 Summarizing the Regression Results

In an unadjusted logistic regression model, participants with
moderate-to-severe depressive symptoms had lower odds of PrEP adherence
than those without moderate-to-severe depressive symptoms (OR = 0.41,
95% CI: 0.06–1.98). However, this association was not statistically
significant (p = 0.302), notably due to the wide confidence interval.
This resulted in considerable uncertainty in the estimated association,
potentially reflecting the small analytic sample and limited number of
participants of this status. Therefore, there is insufficient evidence
to conclude that modterate-to-severe depressive symptom status is
associated with PrEP adherence in this sample.

# 4. Visualization and Descriptive Comparison

## 4.1 PrEP Adherence by Depression Status

``` r
# summarizing adherence by depression status
adherence_summary =
  prep_analysis_df |>
  group_by(depressiveb) |>
  summarize(
    total = n(),
    adherent = sum(adherence == 1),
    non_adherent = sum(adherence == 0),
    adherence_percentage = mean(adherence == 1) * 100,
    .groups = "drop"
  ) |>
  mutate(
    depression_status = case_when(
      depressiveb == 0 ~ "No moderate-to-severe symptoms",
      depressiveb == 1 ~ "Moderate-to-severe symptoms"
    )
  ) |>
  select(
    depression_status,
    total,
    adherent,
    non_adherent,
    adherence_percentage
  )

# displaying a table
adherence_summary |>
  knitr::kable(
    col.names = c(
      "Depression Status",
      "Total Participants",
      "Adherent",
      "Non-adherent",
      "Adherence (%)"
    ),
    caption = "PrEP adherence by depressive symptom status",
    digits = 1,
    align = "lrrrr"
  )
```

| Depression Status | Total Participants | Adherent | Non-adherent | Adherence (%) |
|:---|---:|---:|---:|---:|
| No moderate-to-severe symptoms | 49 | 22 | 27 | 44.9 |
| Moderate-to-severe symptoms | 8 | 2 | 6 | 25.0 |

PrEP adherence by depressive symptom status

``` r
# preparing adherence proportions by depression status
vir_cols <- viridisLite::viridis(2, option = "D")

adherence_plot_df =
  prep_analysis_df |>
  mutate(
    depression_status = case_when(
      depressiveb == 0 ~ "No Moderate-to-Severe Symptoms",
      depressiveb == 1 ~ "Moderate-to-Severe Symptoms"
    ),
    adherence_status = factor(
      case_when(
        adherence == 1 ~ "Adherent",
        adherence == 0 ~ "Non-adherent"
      ),
      levels = c("Adherent", "Non-adherent")
    )
  ) |>
  count(depression_status, adherence_status) |>
  group_by(depression_status) |>
  mutate(
    percentage = n / sum(n) * 100
  ) |>
  ungroup()

# creating a 100% stacked bar plot
adherence_plot_df |>
  ggplot(
    aes(
      x = depression_status,
      y = percentage,
      fill = adherence_status
    )
  ) +
  geom_col(width = 0.6) +
  geom_text(
    aes(
      label = paste0(round(percentage, 1), "%"),
      colour = adherence_status
    ),
    position = position_stack(vjust = 0.5),
    size = 4,
    fontface = "bold"
  ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(0, 100),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_viridis_d(option = "D", begin = 0, end = 1) +
  scale_colour_manual(
    values = c("Adherent" = "white", "Non-adherent" = "black"),
    guide = "none"
  ) +
  labs(
    title = "PrEP Adherence by Depressive Symptom Status",
    x = "Depressive Symptom Status",
    y = "Participants (%)",
    fill = "Adherence Status"
  ) +
theme(
  legend.position = "bottom",
  plot.title = element_text(hjust = 0.5, lineheight = 1.5),
  plot.title.position = "plot"
)
```

<img src="eda_section1_files/figure-gfm/visualizing_statuses-1.png" alt="" width="90%" />

``` r
# creating forest plot of unadjusted odds ratio
unadjusted_model |>
  tidy(conf.int = TRUE, exponentiate = TRUE) |>
  filter(term == "depressiveb") |>
  mutate(term = "Moderate-to-Severe Depressive Symptom Status") |>
  ggplot(aes(x = estimate, y = term)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.15,
    orientation = "y",
    colour = vir_cols[1],
    linewidth = 0.8
  ) +
  geom_point(size = 3, colour = vir_cols[1], fill = vir_cols[2], shape = 21, stroke = 1.2) +
scale_x_log10(expand = expansion(mult = c(0.15, 0.25))) +
  labs(
    title = "Association Between Depressive Symptom Status and PrEP Adherence",
    x = "Odds Ratio (Log Scale)",
    y = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom",
  plot.title = element_text(hjust = 1, lineheight = 1.15),
  plot.title.position = "plot"
)
```

<img src="eda_section1_files/figure-gfm/visualizing_statuses-2.png" alt="" width="90%" />

## 4.2 Summarizing the Visualizations

Of the 57 participants included in the analysis, 8 were classified in
the moderate-to-severe symptom group and 49 were not. The descriptive
table shows that 22 of the 49 participants without moderate-to-severe
symptoms were adherent (44.9%), compared with 2 of the 8 participants
with moderate-to-severe symptoms (25.0%).

The stacked bar plot illustrates this difference in PreP adherence
distributions, with non-adherence more common among participants with
moderate-to-severe depressive symptoms (75.0% vs. 55.1%).

The forest plot presents the corresponding unadjusted logistic
regression estimate. Participants with moderate-to-severe depressive
symptoms had lower estimated odds of PrEP adherence (OR = 0.41, 95% CI:
0.06–1.98). However, this association was not statistically significant
(p = 0.302).

Overall, the findings show no meaningful association between
moderate-to-severe depressive symptoms and PrEP adherence; substantial
uncertainty remains due to the small number of participants with
depressive symptoms.

# 5. Adjusted Statistical Analysis

## 5.1 Examining Potential Confounding Variables

``` r
# selecting potential confounding variables
candidate_confounders_df =
  prep_analysis_df |>
  select(
    under21,
    educatb,
    marital,
    salaried,
    student,
    parityf,
    risk,
    mult_partners,
    ptner_age,
    partner_positivef,
    condomlessf,
    pepf,
    stif,
    ipvf,
    trans_sexf
  )

# examining distributions and missingness
candidate_confounders_df |>
  mutate(
    across(everything(), as.character)
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "category"
  ) |>
  mutate(
    category = replace_na(category, "Missing")
  ) |>
  count(variable, category) |>
  group_by(variable) |>
  mutate(
    percentage = n / sum(n) * 100
  ) |>
  ungroup()
```

    ## # A tibble: 35 × 4
    ##    variable      category         n percentage
    ##    <chr>         <chr>        <int>      <dbl>
    ##  1 condomlessf   NO              21       36.8
    ##  2 condomlessf   YES             36       63.2
    ##  3 educatb       post_primary    44       77.2
    ##  4 educatb       primary         13       22.8
    ##  5 ipvf          NO              48       84.2
    ##  6 ipvf          YES              9       15.8
    ##  7 marital       married         15       26.3
    ##  8 marital       single          42       73.7
    ##  9 mult_partners NO              44       77.2
    ## 10 mult_partners Yes             13       22.8
    ## # ℹ 25 more rows

## 5.2 Summarizing Potential Confounding Variables

The distributions of potential confounding variables were examined among
the 57 participants in the analytic sample. Several variables had
reasonably represented categories, including age (`under21`),
educational attainment (`educatb`), marital status (`marital`),
employment status (`salaried`) and partner age (`ptner_age`). Other
variables had relatively sparse categories, particularly previous PrEP
use (`prepf`), transnational sex (`trans_sexf`) and partner HIV-positive
status (`partner_positivef`). For example, one participant reported
previous PrEP use, while five reported having an HIV-positive partner.

These findings highlight differences in the distribution and
representation of potential confounding variables within the analytic
sample. Variables with sparse categories may be unsuitable for inclusion
in conventional multivariable logistic regression because of the risk of
unstable estimates. Consequently, further consideration of the
variables’ theoretical relevance, distributions and potential
relationships with depressive symptom status and PrEP adherence is
necessary before selecting an appropriate adjustment set.

## 5.3 Examining Potential Confounders by Depression Status

``` r
# examining candidate confounders by depression status
prep_analysis_df |>
  select(
    depressiveb,
    under21,
    educatb,
    marital,
    salaried,
    student,
    parityf,
    risk,
    mult_partners,
    ptner_age,
    partner_positivef,
    condomlessf,
    pepf,
    stif,
    ipvf,
    trans_sexf
  ) |>
  mutate(
    across(
      -depressiveb,
      as.character
    )
  ) |>
  pivot_longer(
    cols = -depressiveb,
    names_to = "variable",
    values_to = "category"
  ) |>
  count(variable, category, depressiveb) |>
  group_by(variable, depressiveb) |>
  mutate(
    percentage = n / sum(n) * 100
  ) |>
  ungroup()
```

    ## # A tibble: 66 × 5
    ##    variable    category     depressiveb     n percentage
    ##    <chr>       <chr>              <dbl> <int>      <dbl>
    ##  1 condomlessf NO                     0    17       34.7
    ##  2 condomlessf NO                     1     4       50  
    ##  3 condomlessf YES                    0    32       65.3
    ##  4 condomlessf YES                    1     4       50  
    ##  5 educatb     post_primary           0    37       75.5
    ##  6 educatb     post_primary           1     7       87.5
    ##  7 educatb     primary                0    12       24.5
    ##  8 educatb     primary                1     1       12.5
    ##  9 ipvf        NO                     0    41       83.7
    ## 10 ipvf        NO                     1     7       87.5
    ## # ℹ 56 more rows

## 5.4 Summarizing Potential Confounders by Depressive Symptom Status

The distribution of potential confounding variables differed across
depressive symptom severity groups. Notably, participants with
moderate-to-severe depressive symptoms were more likely to report having
a partner aged under 25 years (87.5% vs. 46.9%) and medium perceived HIV
risk (62.5% vs. 20.4%) compared with participants without
moderate-to-severe depressive symptoms. All participants with
moderate-to-severe depressive symptoms were single, compared with 69.4%
of those without moderate-to-severe symptoms. Post-primary education was
common in both groups (87.5% vs. 75.5%), while employment status and
reported intimate partner violence (IPV; `ipvf`) showed relatively
similar distributions.

Several variables also contained sparse categories, particularly marital
status (`marital`) and partner age (`ptner_age`), which may create
estimation difficulties if included in multivariable logistic
regression. These descriptive findings identify potential differences in
participant characteristics across depressive symptom groups but do not
establish confounding. Further examination of their distributions by
PrEP adherence status, alongside consideration of their theoretical and
causal relevance, is necessary before selecting variables for
adjustment.

## 5.5 Examining Potential Confounders by PrEP Adherence Status

``` r
# examining candidate confounders by adherence status
prep_analysis_df |>
  select(
    adherence,
    under21,
    educatb,
    marital,
    salaried,
    student,
    parityf,
    risk,
    mult_partners,
    ptner_age,
    partner_positivef,
    condomlessf,
    pepf,
    stif,
    ipvf,
    trans_sexf
  ) |>
  mutate(
    across(
      -adherence,
      as.character
    )
  ) |>
  pivot_longer(
    cols = -adherence,
    names_to = "variable",
    values_to = "category"
  ) |>
  count(variable, category, adherence) |>
  group_by(variable, adherence) |>
  mutate(
    percentage = n / sum(n) * 100
  ) |>
  ungroup()
```

    ## # A tibble: 68 × 5
    ##    variable    category     adherence     n percentage
    ##    <chr>       <chr>            <dbl> <int>      <dbl>
    ##  1 condomlessf NO                   0    11       33.3
    ##  2 condomlessf NO                   1    10       41.7
    ##  3 condomlessf YES                  0    22       66.7
    ##  4 condomlessf YES                  1    14       58.3
    ##  5 educatb     post_primary         0    25       75.8
    ##  6 educatb     post_primary         1    19       79.2
    ##  7 educatb     primary              0     8       24.2
    ##  8 educatb     primary              1     5       20.8
    ##  9 ipvf        NO                   0    27       81.8
    ## 10 ipvf        NO                   1    21       87.5
    ## # ℹ 58 more rows

## 5.6 Summarizing Potential Confounders by PrEP Adherence Status

The distribution of potential confounding variables was compared between
participants classified as PrEP adherent and non-adherent. Post-primary
education was similarly prevalent among adherent and non-adherent
participants (79.2% vs. 75.8%), as was salaried employment (37.5%
vs. 42.4%). Reported IPV was slightly more common among non-adherent
participants (18.2% versus 12.5%), while reported STI history was also
more prevalent in this group (24.2% vs. 8.3%). Multiple partnerships
were reported by 27.3% of non-adherent participants compared with 16.7%
of adherent participants.

Other characteristics, including age (`under21`), marital status, and
partner age (`ptner_age`), showed relatively similar distributions
across adherence groups. These descriptive differences provide an
initial understanding of participant characteristics potentially related
to PrEP adherence. However, they do not establish independent
associations or identify confounders. Variable selection for the
adjusted model should also consider theoretical relevance, temporal
ordering, and the limited sample size.

## 5.7 Selecting Variables for Adjustment

``` r
# identifying variables selected for initial adjustment
adjustment_variables =
  prep_analysis_df |>
  select(
    depressiveb,
    adherence,
    under21,
    educatb
  )

# examining the selected variables
glimpse(adjustment_variables)
```

    ## Rows: 57
    ## Columns: 4
    ## $ depressiveb <dbl> 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0…
    ## $ adherence   <dbl> 0, 1, 1, 0, 1, 1, 1, 0, 0, 0, 1, 0, 1, 0, 1, 1, 0, 0, 1, 1, 1, 0, 0, 0, 0, 1, 0, 0…
    ## $ under21     <lgl> FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE…
    ## $ educatb     <chr> "post_primary", "primary", "post_primary", "post_primary", "post_primary", "post_p…

``` r
# examining completeness
adjustment_variables |>
  summarize(
    across(
      everything(),
      ~ sum(is.na(.x))
    )
  )
```

    ## # A tibble: 1 × 4
    ##   depressiveb adherence under21 educatb
    ##         <int>     <int>   <int>   <int>
    ## 1           0         0       0       0

## 5.8 Summarizing Variable Selection for Adjustment

Age and educational attainment (`educatb`) were selected as initial
candidate adjustment variables based on their relevance to depressive
symptom status and PrEP adherence. The resulting dataset contained 57
participants with complete information on depressive symptom status,
PrEP adherence and both candidate adjustment variables. No additional
observations were excluded due to missing data.

Given the limited analytic sample and the small number of participants
in the moderate-to-severe depressive symptom subgroup, a parsimonious
adjustment strategy was prioritized. These variables were therefore
retained for further assessment in the adjusted logistic regression
model, subject to evaluation of model stability and the appropriateness
of the proposed adjustment set.

## 5.9 Fitting the Adjusted Logistic Regression

``` r
# fitting the adjusted logistic regression model
adjusted_model =
  glm(
    adherence ~ depressiveb + under21 + educatb,
    data = adjustment_variables,
    family = binomial(link = "logit")
  )

# examining adjusted model results
summary(adjusted_model)
```

    ## 
    ## Call:
    ## glm(formula = adherence ~ depressiveb + under21 + educatb, family = binomial(link = "logit"), 
    ##     data = adjustment_variables)
    ## 
    ## Coefficients:
    ##                Estimate Std. Error z value Pr(>|z|)
    ## (Intercept)     0.06988    0.42136   0.166    0.868
    ## depressiveb    -1.03628    0.88887  -1.166    0.244
    ## under21TRUE    -0.44787    0.56417  -0.794    0.427
    ## educatbprimary -0.31378    0.66357  -0.473    0.636
    ## 
    ## (Dispersion parameter for binomial family taken to be 1)
    ## 
    ##     Null deviance: 77.592  on 56  degrees of freedom
    ## Residual deviance: 75.606  on 53  degrees of freedom
    ## AIC: 83.606
    ## 
    ## Number of Fisher Scoring iterations: 4

## 5.10 Summarizing the Adjusted Logistic Regression

An adjusted logistic regression model was fitted to examine the
association between moderate-to-severe depressive symptoms and PrEP
adherence while accounting for age and educational attainment. The
coefficient for depressive symptom status was negative (-1.036),
suggesting lower log odds of PrEP adherence among participants with
moderate-to-severe depressive symptoms after adjustment. However, this
association was not statistically significant (p = 0.244).

Neither age (p = 0.427) nor educational attainment (p = 0.636) was
statistically significantly associated with PrEP adherence in the
adjusted model. These findings should be interpreted cautiously given
the small analytical sample and limited number of participants with
moderate-to-severe depressive symptoms. Adjusted odds ratios and their
corresponding 95% confidence intervals are examined in the subsequent
analysis to quantify the magnitude and precision of these associations.

## 5.11 Estimating Adjusted Odds Ratios and 95% Confidence Intervals

``` r
# calculating adjusted odds ratios and 95% confidence intervals
adjusted_model |>
  tidy(
    conf.int = TRUE,
    exponentiate = TRUE
  )
```

    ## # A tibble: 4 × 7
    ##   term           estimate std.error statistic p.value conf.low conf.high
    ##   <chr>             <dbl>     <dbl>     <dbl>   <dbl>    <dbl>     <dbl>
    ## 1 (Intercept)       1.07      0.421     0.166   0.868   0.469       2.50
    ## 2 depressiveb       0.355     0.889    -1.17    0.244   0.0468      1.79
    ## 3 under21TRUE       0.639     0.564    -0.794   0.427   0.205       1.91
    ## 4 educatbprimary    0.731     0.664    -0.473   0.636   0.187       2.63

## 5.12 Summarizing the Adjusted Odds Ratios and 95% Confidence Intervals

After adjustment for age and educational attainment, participants with
moderate-to-severe depressive symptoms had lower estimated odds of PrEP
adherence compared with participants without moderate-to-severe
depressive symptoms (adjusted OR = 0.35, 95% CI: 0.05–1.79). However,
this association was not statistically significant (p = 0.244).

The adjusted odds ratio was slightly lower than the unadjusted estimate
(OR = 0.41, 95% CI: 0.06–1.98), suggesting that adjustment modestly
strengthened the estimated inverse association. Nevertheless, both
confidence intervals included the null value of 1, indicating
considerable uncertainty in the estimates.

Age (adjusted OR = 0.64, 95% CI: 0.21–1.91, p = 0.427) and primary
education (adjusted OR = 0.73, 95% CI: 0.19–2.63, p = 0.636) were also
not statistically significantly associated with PrEP adherence. Overall,
adjustment did not materially change the interpretation of the primary
association, which remained negative but statistically inconclusive.

## 5.13 Comparing Unadjusted and Adjusted Associations

``` r
# extracting unadjusted odds ratios
unadjusted_results =
  unadjusted_model |>
  tidy(
    conf.int = TRUE,
    exponentiate = TRUE
  ) |>
  filter(term == "depressiveb") |>
  mutate(model = "Unadjusted")

# extracting adjusted odds ratios
adjusted_results =
  adjusted_model |>
  tidy(
    conf.int = TRUE,
    exponentiate = TRUE
  ) |>
  filter(term == "depressiveb") |>
  mutate(model = "Adjusted")

# combining regression results
combined_results =
  bind_rows(
    unadjusted_results,
    adjusted_results
  ) |>
  select(
    model,
    estimate,
    conf.low,
    conf.high,
    p.value
  )

# displaying comparison table
combined_results |>
  knitr::kable(
    col.names = c(
      "Model",
      "Odds Ratio",
      "Lower 95% CI",
      "Upper 95% CI",
      "P-value"
    ),
    digits = 3,
    caption = "Comparison of unadjusted and adjusted associations"
  )
```

| Model      | Odds Ratio | Lower 95% CI | Upper 95% CI | P-value |
|:-----------|-----------:|-------------:|-------------:|--------:|
| Unadjusted |      0.409 |        0.056 |        1.981 |   0.302 |
| Adjusted   |      0.355 |        0.047 |        1.788 |   0.244 |

Comparison of unadjusted and adjusted associations

## 5.14 Summarizing the Comparison of Unadjusted and Adjusted Associations

Comparison of the unadjusted and adjusted logistic regression models
demonstrated a modest change in the estimated association between
depressive symptom status and PrEP adherence following adjustment for
age and educational attainment. The unadjusted odds ratio was 0.41 (95%
CI: 0.06–1.98, p = 0.302), compared with an adjusted odds ratio of 0.35
(95% CI: 0.05–1.79, p = 0.244).

Both models suggested lower odds of PrEP adherence among participants
with moderate-to-severe depressive symptoms. Adjustment resulted in a
slightly lower odds ratio and narrower confidence interval, although
substantial uncertainty remained. Neither estimate was statistically
significant, and both confidence intervals included the null value.

Overall, adjustment for age and educational attainment did not
substantially alter the direction or interpretation of the observed
association. However, the limited analytic sample and small number of
participants with moderate-to-severe depressive symptoms restrict the
precision and reliability of these estimates.

## 5.15 Visualizing the Unadjusted and Adjusted Associations

``` r
# preparing results for the combined forest plot
combined_plot_df <- combined_results
combined_plot_df$model <- factor(
  combined_plot_df$model,
  levels = c("Unadjusted", "Adjusted")
)
combined_plot_df$model_label <- ifelse(
  combined_plot_df$model == "Unadjusted",
  "Unadjusted model",
  ifelse(combined_plot_df$model == "Adjusted", "Adjusted Model", NA)
)

title_combined <- paste(
  strwrap(
    "Unadjusted and Adjusted Associations Between Depressive Symptoms and PrEP Adherence",
    width = 45
  ),
  collapse = "\n"
)

combined_plot_df |>
  ggplot(
    aes(
      x = estimate,
      y = model_label
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "grey40"
  ) +
  geom_errorbar(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    width = 0.15,
    orientation = "y",
    colour = vir_cols[1],
    linewidth = 0.8
  ) +
  geom_point(
    size = 3,
    colour = vir_cols[1],
    fill = vir_cols[2],
    shape = 21,
    stroke = 1.2
  ) +
  scale_x_log10(expand = expansion(mult = c(0.15, 0.25))) +
  labs(
    title = title_combined,
    x = "Odds Ratio (Log Scale)",
    y = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, lineheight = 1.15),
    plot.title.position = "plot"
  )
```

<img src="eda_section1_files/figure-gfm/visualizing_unadjusted_adjusted-1.png" alt="" width="90%" />

## 5.16 Summarizing the Visualizations

The combined forest plot illustrates the estimated associations between
moderate-to-severe depressive symptom status and PrEP adherence from the
unadjusted and adjusted logistic regression models. Both point estimates
were below the null value of 1, indicating lower estimated odds of PrEP
adherence among participants with moderate-to-severe depressive
symptoms.

The unadjusted model produced an odds ratio of 0.41 (95% CI: 0.06–1.98),
while the adjusted model produced an odds ratio of 0.35 (95% CI:
0.05–1.79). Adjustment for age and educational attainment resulted in a
modest shift in the estimated association towards a stronger inverse
relationship.

However, both confidence intervals crossed the reference line at an odds
ratio of 1, consistent with the absence of statistically significant
evidence of an association in either model. The wide confidence
intervals also demonstrate considerable uncertainty surrounding both
estimates.

Overall, the visualization reinforces the findings from the regression
analyses: moderate-to-severe depressive symptoms were associated with
lower estimated odds of PrEP adherence, but the available data provide
insufficient evidence to establish a statistically significant
association.
