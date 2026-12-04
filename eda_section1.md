DS Final Project EDA Section 1
================
Madeline Sharp
2026-12-01

# 1. Data Preparation and Inspection

## 1.1 Loading and Inspecting the CSV Data

``` r
# loading the CSV data
kenya_df = 
  read_csv(
    file = paste0(
      "/Users/madelinesharp/Documents/Edification/Work/CUMC/",
      "Courses (2026-2028)/Fall 2026/BISTP8105/Final/Sources/",
      "Repository_dataset_limited.csv"), 
    na = c("", "NA", ".")
    ) |>
  janitor::clean_names()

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
    ## $ pt_id             <chr> "50-001", "50-002", "50-003", "50-004", "50-005", "5…
    ## $ ever_preg         <dbl> 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 1, 1, 1, 0, 1, 1, 1…
    ## $ phq_1             <dbl> 0, 0, 0, 0, 0, 3, 0, 1, 2, 0, 2, 1, 0, 0, 0, 1, 0, 2…
    ## $ phq_2             <dbl> 0, 0, 0, 0, 0, 0, 2, 1, 0, 1, 2, 1, 0, 0, 2, 1, 0, 1…
    ## $ phq_3             <dbl> 0, 0, 0, 2, 0, 1, 0, 0, 2, 1, 3, 0, 3, 0, 1, 0, 1, 2…
    ## $ phq_4             <dbl> 0, 3, 1, 0, 0, 2, 0, 1, 0, 0, 2, 1, 0, 0, 0, 0, 0, 1…
    ## $ phq_5             <dbl> 0, 1, 0, 0, 0, 2, 0, 0, 0, 0, 2, 1, 2, 0, 1, 0, 0, 2…
    ## $ phq_6             <dbl> 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0…
    ## $ phq_7             <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0…
    ## $ phq_8             <dbl> 1, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 0, 0, 0, 0, 0, 0…
    ## $ phq_9             <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0…
    ## $ phq_10            <dbl> 0, 0, 1, 1, 1, 0, 0, 1, 1, 1, 1, 1, 0, 1, 0, 1, 1, 1…
    ## $ phq_11            <dbl> 1, 1, 1, 1, 2, 2, 1, 2, 2, 1, 2, 2, 2, 2, 1, 2, 2, 3…
    ## $ under21           <lgl> FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALS…
    ## $ educatb           <chr> "primary", "post_primary", "post_primary", "primary"…
    ## $ marital           <chr> "single", "married", "married", "married", "single",…
    ## $ salaried          <chr> "No", "Yes", "No", "Yes", "Yes", "No", "No", "Yes", …
    ## $ student           <chr> "No", "No", "No", "No", "No", "No", "No", "No", "No"…
    ## $ parityf           <chr> "Once", "More than Once", "Once", "Once", "Once", "M…
    ## $ risk              <chr> "Dont Know", "low", "low", "low", "low", "low", "low…
    ## $ mult_partners     <chr> "Yes", "NO", "Yes", "NO", "NO", "NO", "NO", "NO", "N…
    ## $ ptner_age         <chr> "<25 years", "≥25 years", "≥25 years", "≥25 years", …
    ## $ partner_positivef <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "Not…
    ## $ condomlessf       <chr> "NO", "YES", "YES", "NO", "YES", "YES", "YES", "YES"…
    ## $ pepf              <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"…
    ## $ stif              <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"…
    ## $ ipvf              <chr> "NO", "NO", "NO", "NO", "YES", "NO", "NO", "YES", "N…
    ## $ trans_sexf        <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"…
    ## $ prep_usef         <chr> "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"…
    ## $ depressiveb       <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0…
    ## $ adherenceb        <chr> NA, NA, NA, NA, NA, NA, NA, "Yes", NA, NA, "No", "Ye…

## 1.2 Summarizing the Dataset

The dataset comprised 300 participants and 31 variables. Variables
included pt_id, ever_preg, phq_1, phq_2, phq_3, phq_4, phq_5, phq_6,
phq_7, phq_8, phq_9, phq_10, phq_11, under21, educatb, marital,
salaried, student, parityf, risk, mult_partners, ptner_age,
partner_positivef, condomlessf, pepf, stif, ipvf, trans_sexf, prep_usef,
depressiveb, adherenceb. The primary exposure variable, `depressiveb`,
was stored as numeric, while the outcome variable, `adherenceb`, was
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

Among the 300 participants, 14.3% (n = 43) had moderate-to-severe
depressive symptoms, while 85.7% (n = 257) did not. PrEP adherence
information was available for 58 participants. Of these, 43.1% (n = 25)
were classified as adherent and 56.9% (n = 33) as non-adherent.

When stratified by depressive symptom status, 46% of participants
without moderate-to-severe depressive symptoms were adherent, compared
with 25% of those with moderate-to-severe depressive symptoms.

These findings suggest a potentially lower proportion of PrEP adherence
among participants with moderate-to-severe depressive symptoms. However,
only 8 participants with moderate-to-severe depressive symptoms had
available adherence information, limiting the precision of this
comparison.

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

The cross-tabulation of PrEP use and adherence status revealed that 57
participants reporting PrEP use had available adherence information, of
whom 42.1% (n = 24) were adherent and 57.9% (n = 33) were non-adherent.
Among participants reporting no PrEP use, 241 had missing adherence
information, while 1 was classified as adherent.

These findings suggest that adherence information was primarily
available among participants reporting PrEP use. Two observations were
inconsistent with this pattern: one participant reported no PrEP use but
was classified as adherent, while another reported PrEP use but had
missing adherence information. These observations will be considered
when defining the analytical sample for the regression model.

# 3. Analytical Sample and Statistical Modeling

## 3.1 Preparing the Analytical Sample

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

## 3.2 Summarizing the Analytical Sample

The analytical sample comprised 57 participants who reported PrEP use
and had complete information on depressive symptom status and adherence.
Of these, 49 did not have moderate-to-severe depressive symptoms, while
8 did. Overall, 24 participants were classified as adherent and 33 as
non-adherent.

When stratified by depressive symptom status, 44.9% of participants
without moderate-to-severe depressive symptoms were adherent, compared
with 25% of participants with moderate-to-severe depressive symptoms.
These findings suggest a potentially lower proportion of PrEP adherence
among participants experiencing moderate-to-severe depressive symptoms.
However, the small number of participants in the latter group warrants
caution when interpreting this difference.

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
lower estimated log-odds of adherence among participants with
moderate-to-severe depressive symptoms compared with those without these
symptoms.

The association was not statistically significant (p = 0.302), providing
insufficient evidence of an association between depressive symptom
status and PrEP adherence in this sample. The standard error of the
estimated coefficient (SE = 0.866) also indicates considerable
uncertainty in the estimate.

These findings suggest a potentially negative association between
moderate-to-severe depressive symptoms and PrEP adherence. However,
further examination using odds ratios and corresponding 95% confidence
intervals is necessary to assess the magnitude and precision of the
estimated association.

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

The unadjusted logistic regression suggested that participants with
moderate-to-severe depressive symptoms had lower odds of PrEP adherence
compared with those without moderate-to-severe depressive symptoms (OR =
0.41, 95% CI: 0.06–1.98). However, this association was not
statistically significant (p = 0.302). The wide confidence interval
indicates considerable uncertainty in the estimated association,
potentially reflecting the small analytical sample and limited number of
participants with moderate-to-severe depressive symptoms. Therefore,
there is insufficient evidence to conclude that depressive symptom
status is associated with PrEP adherence in this sample.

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

# displaying a reader-friendly table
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
adherence_plot_df =
  prep_analysis_df |>
  mutate(
    depression_status = case_when(
      depressiveb == 0 ~ "No moderate-to-severe symptoms",
      depressiveb == 1 ~ "Moderate-to-severe symptoms"
    ),
    adherence_status = case_when(
      adherence == 1 ~ "Adherent",
      adherence == 0 ~ "Non-adherent"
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
    aes(label = paste0(round(percentage, 1), "%")),
    position = position_stack(vjust = 0.5),
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(0, 100),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_viridis_d() +
  labs(
    title = "PrEP Adherence by Depressive Symptom Status",
    x = "Depressive Symptom Status",
    y = "Participants (%)",
    fill = "Adherence Status"
  )
```

<img src="eda_section1_files/figure-gfm/visualizing_statuses-1.png" alt="" width="90%" />

``` r
# creating forest plot of unadjusted odds ratio
unadjusted_model |>
  tidy(conf.int = TRUE, exponentiate = TRUE) |>
  filter(term == "depressiveb") |>
  mutate(term = "Moderate-to-severe depressive symptoms") |>
  ggplot(aes(x = estimate, y = term)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.15,
    orientation = "y"
) +
  geom_point(size = 3, colour = "#287C8E") +
  scale_x_log10() +
  labs(
    title = "Association Between Depressive Symptoms and PrEP Adherence",
    x = "Odds Ratio (log scale)",
    y = NULL
  )
```

<img src="eda_section1_files/figure-gfm/visualizing_statuses-2.png" alt="" width="90%" />

## 4.2 Summarizing the Visualizations

Among the 57 participants, 49 did not have moderate-to-severe depressive
symptoms, while 8 did. The descriptive table shows that 22 of the 49
participants without moderate-to-severe symptoms were adherent (44.9%),
compared with 2 of the 8 participants with moderate-to-severe symptoms
(25.0%).

The 100% stacked bar plot illustrates this difference in adherence
distributions, with non-adherence more common among participants with
moderate-to-severe depressive symptoms (75.0% versus 55.1%).

The forest plot presents the corresponding unadjusted logistic
regression estimate. Participants with moderate-to-severe depressive
symptoms had lower estimated odds of PrEP adherence (OR = 0.41, 95% CI:
0.06–1.98). However, this association was not statistically significant
(p = 0.302).

Overall, the findings suggest a potentially negative association between
moderate-to-severe depressive symptoms and PrEP adherence, although
substantial uncertainty remains due to the small number of participants
with depressive symptoms.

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
the 57 participants in the analytical sample. Several variables had
reasonably represented categories, including age (`under21`),
educational attainment (`educatb`), marital status (`marital`),
employment status (`salaried`) and partner age (`ptner_age`). Other
variables had relatively sparse categories, particularly previous PEP
use (`pepf`), transactional sex (`trans_sexf`) and partner HIV-positive
status (`partner_positivef`). For example, only one participant reported
previous PEP use, while five reported having an HIV-positive partner.

These findings highlight differences in the distribution and
representation of potential confounding variables within the analytical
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
depressive symptom groups. Notably, participants with moderate-to-severe
depressive symptoms were more likely to report having a partner aged
under 25 years (87.5% versus 46.9%) and medium perceived HIV risk (62.5%
versus 20.4%) compared with participants without moderate-to-severe
depressive symptoms. All participants with moderate-to-severe depressive
symptoms were single, compared with 69.4% of those without
moderate-to-severe symptoms. Post-primary education was common in both
groups (87.5% versus 75.5%), while employment status and reported
intimate partner violence showed relatively similar distributions.

Several variables also contained sparse categories, particularly marital
status and partner age, which may create estimation difficulties if
included in multivariable logistic regression. These descriptive
findings identify potential differences in participant characteristics
across depressive symptom groups but do not establish confounding.
Further examination of their distributions by PrEP adherence status,
alongside consideration of their theoretical and causal relevance, is
necessary before selecting variables for adjustment.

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
participants classified as adherent and non-adherent. Post-primary
education was similarly prevalent among adherent and non-adherent
participants (79.2% versus 75.8%), as was salaried employment (37.5%
versus 42.4%). Reported intimate partner violence was somewhat more
common among non-adherent participants (18.2% versus 12.5%), while
reported STI history was also more prevalent in this group (24.2% versus
8.3%). Multiple partnerships were reported by 27.3% of non-adherent
participants compared with 16.7% of adherent participants.

Other characteristics, including age, marital status and partner age,
showed relatively similar distributions across adherence groups. These
descriptive differences provide an initial understanding of participant
characteristics potentially related to PrEP adherence. However, they do
not establish independent associations or identify confounders. Variable
selection for the adjusted model should therefore also consider
theoretical relevance, potential causal relationships, temporal ordering
and the limited sample size.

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
    ## $ depressiveb <dbl> 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1, 0, 0, 0, 0, 0, 0…
    ## $ adherence   <dbl> 0, 1, 1, 0, 1, 1, 1, 0, 0, 0, 1, 0, 1, 0, 1, 1, 0, 0, 1, 1…
    ## $ under21     <lgl> FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE,…
    ## $ educatb     <chr> "post_primary", "primary", "post_primary", "post_primary",…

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

Age (under21) and educational attainment (educatb) were selected as
initial candidate adjustment variables based on their potential
relevance to depressive symptom status and PrEP adherence. The resulting
dataset contained 57 participants with complete information on
depressive symptom status, PrEP adherence and both candidate adjustment
variables. No additional observations were excluded due to missing data.

Given the limited analytical sample and the small number of participants
with moderate-to-severe depressive symptoms, a parsimonious adjustment
strategy was prioritised. These variables were therefore retained for
further assessment in the adjusted logistic regression model, subject to
evaluation of model stability and the appropriateness of the proposed
adjustment set.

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
association. However, the limited analytical sample and small number of
participants with moderate-to-severe depressive symptoms restrict the
precision and reliability of these estimates.

## 5.15 Visualizing the Unadjusted and Adjusted Associations

``` r
# preparing results for the combined forest plot
combined_results |>
  mutate(
    model = factor(
      model,
      levels = c("Unadjusted", "Adjusted")
    ),
    model_label = case_when(
      model == "Unadjusted" ~ "Unadjusted model",
      model == "Adjusted" ~ "Adjusted model"
    )
  ) |>
  ggplot(
    aes(
      x = estimate,
      y = model_label,
      colour = model
    )
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_errorbar(
    aes(
      xmin = conf.low,
      xmax = conf.high
    ),
    width = 0.15,
    orientation = "y"
  ) +
  geom_point(size = 3) +
  scale_x_log10() +
  scale_colour_viridis_d() +
  labs(
    title = "Unadjusted and Adjusted Associations Between",
    subtitle = "Depressive Symptoms and PrEP Adherence",
    x = "Odds Ratio (log scale)",
    y = NULL,
    colour = "Regression Model"
  ) +
  theme(
    legend.position = "none"
  )
```

<img src="eda_section1_files/figure-gfm/visualizing_unadjusted_adjusted-1.png" alt="" width="90%" />

## 5.16 Summarizing the Visualizations

The combined forest plot illustrates the estimated associations between
moderate-to-severe depressive symptoms and PrEP adherence from the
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

# 6. Limitations

Several limitations should be considered when interpreting these
findings.

1.  **Small analytical sample:** The analytical sample comprised 57
    participants, of whom only 8 had moderate-to-severe depressive
    symptoms. Furthermore, only 2 participants in this group were
    classified as adherent. This limited sample size reduces the
    precision of the estimated associations and restricts the number of
    covariates that can reasonably be included in an adjusted model.
    Consequently, the findings should be interpreted cautiously.

2.  **Substantial missing adherence information:** Adherence information
    was missing for 242 (80.7%) of the original 300 participants.
    Consequently, the primary analysis was restricted to participants
    reporting PrEP use with available adherence information. This
    substantial missingness may have introduced selection bias if
    participants with and without available adherence information
    differed systematically in their depressive symptom status or other
    relevant characteristics.

3.  **Imprecision of the estimated association:** Both the unadjusted
    and adjusted estimates were imprecise, as reflected by their wide
    95% confidence intervals. The unadjusted model produced an odds
    ratio of 0.41 (95% CI: 0.06–1.98), while the adjusted model produced
    an odds ratio of 0.35 (95% CI: 0.05–1.79). Both confidence intervals
    included the null value of 1, indicating considerable uncertainty
    regarding the magnitude and direction of the underlying association.
    The limited number of participants with moderate-to-severe
    depressive symptoms likely contributed to this imprecision.

4.  **Potential residual confounding:** The initial analysis used
    unadjusted logistic regression and did not account for potential
    confounding. An adjusted model subsequently incorporated age and
    educational attainment. Although the estimated odds ratio changed
    modestly following adjustment, other potentially relevant
    demographic, socioeconomic and behavioural characteristics were not
    included. Therefore, residual confounding may remain. Furthermore,
    the selection of adjustment variables was constrained by the small
    analytical sample and the need to avoid an overly complex model.

5.  **Potential instability of the adjusted model:** The adjusted
    logistic regression included age and educational attainment
    alongside depressive symptom status. However, the small number of
    participants with moderate-to-severe depressive symptoms relative to
    the number of model parameters may have resulted in unstable
    estimates. Conventional logistic regression may be particularly
    sensitive to sparse data, limiting the reliability and
    reproducibility of the adjusted estimates. Further assessment using
    methods designed for small-sample logistic regression would be
    beneficial.

6.  **Limited generalizability:** The findings may have limited
    generalizability beyond the participants included in the analytical
    sample. In particular, the analysis was restricted to participants
    reporting PrEP use with available adherence information. The
    substantial missingness and small number of participants with
    moderate-to-severe depressive symptoms further limit the extent to
    which these findings can be applied to broader populations of PrEP
    users.

Additionally, a data-quality discrepancy was identified in which one
participant reported no PrEP use but was classified as adherent. This
observation was excluded from the primary analysis because the
analytical sample was restricted to participants reporting PrEP use. The
discrepancy could not be resolved using the available dataset
documentation.

A sensitivity analysis incorporating this additional observation was
therefore not conducted because the validity of its adherence
classification could not be established. Including a participant with an
uncertain adherence classification could have produced a
methodologically inappropriate alternative analysis. Further
investigation using the original study documentation would be necessary
to determine whether such an analysis is justified.

# 7. Conclusion

This analysis examined the association between moderate-to-severe
depressive symptoms and PrEP adherence among participants reporting PrEP
use in a dataset of 300 participants. The primary analytical sample
comprised 57 participants with available information on depressive
symptom status and PrEP adherence.

The unadjusted logistic regression suggested that participants with
moderate-to-severe depressive symptoms had lower odds of PrEP adherence
compared with those without moderate-to-severe depressive symptoms (OR =
0.41, 95% CI: 0.06–1.98, p = 0.302). Following adjustment for age and
educational attainment, the estimated association remained inverse, with
an adjusted odds ratio of 0.35 (95% CI: 0.05–1.79, p = 0.244). Although
adjustment modestly strengthened the estimated inverse association,
neither model provided statistically significant evidence of an
association between depressive symptom status and PrEP adherence.

These findings suggest a potential negative relationship between
moderate-to-severe depressive symptoms and PrEP adherence; however,
substantial uncertainty remains. The small analytical sample, limited
number of participants with moderate-to-severe depressive symptoms,
substantial missing adherence information and potential instability of
the adjusted model restrict the strength of the conclusions that can be
drawn.

Further research involving larger samples, more complete adherence data
and appropriately specified adjusted statistical models is needed to
better understand the relationship between depressive symptoms and PrEP
adherence. Such research may help clarify whether depressive symptoms
represent an important factor associated with adherence and inform
strategies to support PrEP use among individuals experiencing mental
health difficulties.
