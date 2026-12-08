clean_data = function(df, rename_cols = TRUE) {
  df <- df |>
  mutate(
    across(where(is.character), str_squish),
    across(where(is.character), str_to_lower),
    risk = recode(risk, "dont know" = "don't know")
  )
  
  binary_factors = c(
    "salaried",
    "student",
    "prep_usef",
    "adherenceb",
    "trans_sexf",
    "ipvf",
    "pepf",
    "condomlessf",
    "mult_partners"
  )
  
  df = df |> 
    mutate(
      across(
        all_of(binary_factors),
        ~ case_when(
          .x == "yes" ~ 1L,
          .x == "no"  ~ 0L,
          TRUE        ~ NA_integer_
        )
      )
    )
  
  if(rename_cols) {
    df = df |>
      rename(
        prep_use = prep_usef,
        adherence_7d = adherenceb,
        perceived_hiv_risk = risk,
        multiple_partners = mult_partners,
        partner_age = ptner_age,
        partner_hiv_positive = partner_positivef,
        condomless_last_sex = condomlessf,
        pep_past_month = pepf,
        sti_past_month = stif,
        ipv_past_month = ipvf,
        transactional_sex = trans_sexf
      ) 
  }
}
