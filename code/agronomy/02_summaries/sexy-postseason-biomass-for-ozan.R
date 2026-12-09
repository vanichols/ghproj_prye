#--make dataset with fall biomass
#--created 9 dec 2026
#--notes:

rm(list = ls())

library(tidyverse)
library(prye)
library(writexl)


# sexy data -------------------------------------------------------------------

a1a <-
  sexy1_fallbio |>
  mutate(plot = as.character(plot)) |>
  left_join(sexy1_plotkey)

a1b <-
  sexy2_fallbio |>
  filter(grepl("N", plot)) |>
  left_join(sexy1_plotkey)


# 2. only keep perennial that had herbicide and no cc-------------------------

a2 <-
  a1a |>
  bind_rows(a1b) |>
  filter(trt_name %in% c("p")) |>
  filter(biomass_cat == "rye re")


# 3. average and sd for each date --------------------------------------------

a3 <-
  a2 |>
  left_join(sexy1_trtkey |> select(trt_name, crop_name), relationship = "many-to-many") |>
  group_by(field_id, sea_name, crop_name, data_type, sampledate_ymd2) |>
  summarise(across(c(value), list(mean = ~ mean(.x, na.rm = TRUE),
                                                                  sd   = ~ sd(.x, na.rm = TRUE)))) |>
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA, .x)))


# 4. clean up -------------------------------------------------------------

a4 <-
  a3 |>
  select(field_id, sea_name, sample_date = sampledate_ymd2,
         data_type, value_mean, value_sd)

a4 |>
  ggplot(aes(sample_date, value_mean)) +
  geom_point(aes(color = crop_name))


# 5. write it -------------------------------------------------------------


a4 |>
  write_xlsx("data/misc/peren-rye-manual-postseason-bio-samp-for-ozan.xlsx")



# 6. make meta data -------------------------------------------------------

ncol <- ncol(a4)

a6 <-
  a4 |>
  mutate(across(where(is.numeric), ~ round(.x, 2))) |>
  mutate(across(everything(), as.character)) |>
  pivot_longer(everything()) |>
  slice(1:ncol) |>
  mutate(desc = case_when(
    name == "crop_name" ~ "Annual (a) or perennial (p) rye",
    name == "field_id" ~ "Shorthand for a unique field in Flakkbjerg, (sexy1, sexy2)",
    name == "sea_name" ~ "Growing season (perennial rye is planted in the winter; 24/25, 25/26)",
    name == "sample_date" ~ "Date of biomass sample (yyyy-mm-dd)",
    name == "data_type" ~ "Biomass taken following grain harvest before frost",
    name == "value_mean" ~ "Mean biomass over four replications in kg per ha, hand harvested two 0.25 m2 quadrats per plot",
    name == "value_sd" ~ "Standard deviation of biomass over four replications",
    TRUE ~ NA)) |>
  rename(column_name = name, example_value = value) |>
  mutate(dataset = "peren rye, manual bio samp") |>
  select(dataset, everything())

a6  |>
  write_xlsx("data/misc/peren-rye-manual-postseason-bio-samp-for-ozan-METADATA.xlsx")


