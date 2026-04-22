library(tidyverse)
library(readxl)
library(googledrive)
library(openxlsx)

drive_id <- "11CTx4WyCf2tPNVNNFDwhyywkdHPPokMV"


county_sya_file <- "assignment_1/county_sya.xlsx"

if (!file.exists(county_sya_file)) {
  drive_download(as_id(drive_id), path = county_sya_file)
}

county_sya <- read_xlsx(county_sya_file, skip = 1) |>
  filter(
    year == 2024,
    county %in%
      c("Alamosa", "Denver", "Kit Carson", "Mesa", "Washington", "Weld")
  ) |>
  pivot_longer(
    cols = contains("population"),
    names_to = "sex",
    values_to = "population"
  ) |>
  mutate(
    sex = str_remove(sex, "population"),
    workforce_cat = cut(
      age,
      breaks = c(0, 18, 25, 45, 65, Inf),
      labels = c(
        "Children",
        "Early Career/Education (18 to 24)",
        "Mid Career",
        "Late Career",
        "Retiree"
      ),
      right = FALSE
    )
  )

pop_sex_county <- county_sya |>
  summarize(
    population = sum(population),
    .by = c("county", "sex")
  )

pop_sex_county_workforce_cat <- county_sya |>
  summarize(
    population = sum(population),
    .by = c("county", "sex", "workforce_cat")
  ) |>
  mutate(
    workforce_cat_pct_sex_county = population / sum(population),
    .by = c("county", "sex")
  )


openxlsx::write.xlsx(
  pop_sex_county_workforce_cat,
  "assignment_1/assignment_1_GT.xlsx"
)
