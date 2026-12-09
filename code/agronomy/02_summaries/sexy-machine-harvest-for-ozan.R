#--make dataset with machine harvest data for ozan
#--created 2 dec 2026
#--notes:

rm(list = ls())

library(tidyverse)
library(prye)
library(writexl)

# sexy data -------------------------------------------------------------------

a1a <-
  sexy1_harvest |>
  left_join(sexy1_plotkey)

a1b <-
  sexy2_harvest |>
  left_join(sexy2_plotkey)


# 2. only keep perennial rye data that had herbicide -------------------------


a2 <-
  a1a |>
  bind_rows(a1b) |>
  filter(trt_name %in% c("p", "pcc", "a", "acc")) |>
  left_join(sexy1_trtkey |> select(trt_name, crop_name)) |>
  filter(name %in% c("machine_drygrain_Mgha", "machine_drystraw_Mgha"))


# 3. average and sd for each type --------------------------------------------

a3 <-
  a2 |>
  group_by(field_id, sea_name, harvestdate_ymd, crop_name, name) |>
  summarise(mean = mean(value, na.rm = TRUE),
            sd   = sd(value, na.rm = TRUE)) |>
  mutate(notes = ifelse(sea_name == "24/25", "Two pass system, straw harvested from ground on second pass", "One pass system using a combine to collect and weigh straw"))


# 5. write it -------------------------------------------------------------


a3 |>
  write_xlsx("data/misc/peren-rye-machine-harvest-for-ozan.xlsx")


# 6. make meta data -------------------------------------------------------

ncol <- ncol(a3)

a4 <-
  a3 |>
  ungroup() |>
  mutate(across(where(is.numeric), ~ round(.x, 2))) |>
  mutate(across(everything(), as.character),
         harvestdate_ymd = as.character(harvestdate_ymd)) |>
  pivot_longer(everything()) |>
  slice(1:ncol) |>
  mutate(desc = case_when(
    name == "field_id" ~ "Shorthand for a unique field in Flakkbjerg, (sexy1, sexy2)",
    name == "sea_name" ~ "Growing season (perennial rye is planted in the winter; 24/25, 25/26)",
    name == "harvestdate_ymd" ~ "Date of harvest (yyyy-mm-dd)",
    name == "crop_name" ~ "Annual (a) or perennial (p) rye",
    name == "name" ~ "Indicates straw or grain values",
    name == "mean" ~ "Mean value over four replications",
    name == "sd" ~ "Standard deviation over four replications",
    name == "notes" ~ "Indicates how the straw harvest was done (two pass, one pass)",
    TRUE ~ NA)) |>
  rename(column_name = name, example_value = value) |>
  mutate(dataset = "peren rye, machine harvest") |>
  select(dataset, everything())

a4  |>
  write_xlsx("data/misc/peren-rye-machine-harvest-for-ozan-METADATA.xlsx")
