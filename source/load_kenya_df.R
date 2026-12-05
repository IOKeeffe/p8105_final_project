load_kenya_df = function() {
    df = read_csv(
      file = ("./data/Repository_dataset_limited.csv"), 
      na = c("", "NA", ".")
    ) |>
    janitor::clean_names()
    
    return(df)
}