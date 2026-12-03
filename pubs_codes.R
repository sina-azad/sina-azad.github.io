pacman::p_load(rio, tidyverse, gt, knitr)

# import data file
pubs_codes_data <- import("_pubs_files/publication_codes.xlsx")

# glimpse(pubs_codes_data)

# make gt table
pubs_codes_table <- pubs_codes_data |> 
  mutate(
    Publication = paste0("[", publication_title, "](", publication_link, ")"),
    Codes = paste0("[CODES](", github_link, ")")
  ) |> 
  rename(`Statistical Methods` = statistical_methods) |>
  select(-publication_title, -publication_link, -github_link) |>
  relocate(Publication, Codes, `Statistical Methods`) |>
  kable(
    format = "pipe",
    align = c("l", "c", "l")
  )

pubs_codes_table


