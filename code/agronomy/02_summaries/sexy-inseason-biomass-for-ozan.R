#--make dataset with biomass over time and yields and cn ratio for ozan
#--created 1 dec 2026
#--notes:

rm(list = ls())

library(tidyverse)
library(prye)
library(writexl)


# sexy data -------------------------------------------------------------------

a1a <-
  sexy1_biomass |>
  left_join(sexy1_plotkey)

a1b <-
  sexy2_biomass |>
  left_join(sexy2_plotkey)


# 2. only keep perennial and annual rye data that had herbicide -------------------------


a2 <-
  a1a |>
  bind_rows(a1b) |>
  filter(trt_name %in% c("p", "pcc", "a", "acc"))


# 3. average and sd for each date --------------------------------------------

a3 <-
  a2 |>
  left_join(sexy1_trtkey |> select(trt_name, crop_name), relationship = "many-to-many") |>
  group_by(field_id, sea_name, crop_name, sampledate_ymd) |>
  summarise(across(c(stem_frac, grain_frac, wholeplant_Mg_ha), list(mean = ~ mean(.x, na.rm = TRUE),
                                                                  sd   = ~ sd(.x, na.rm = TRUE)))) |>
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA, .x)))


# 4. clean up -------------------------------------------------------------

a4 <-
  a3 |>
  select(field_id, sea_name, sampledate_ymd,
         wholeplant_Mg_ha_mean, wholeplant_Mg_ha_sd,
         stem_frac = stem_frac_mean,
         grain_frac = grain_frac_mean)

a4 |>
  ggplot(aes(sampledate_ymd, wholeplant_Mg_ha_mean)) +
  geom_point(aes(color = crop_name))


# 5. add cn ratios from sexy1--------------------------------------------------------

#--there are some weird things
c5 <-
  sexy1_cn |>
  filter(data_type == "wholeplant_cn") |>
  group_by(field_id, sea_name, plot, sampledate_ymd, data_type) |>
  summarise(value = mean(value)) |>
  pivot_wider(names_from = data_type, values_from = value)


# 6. get just a and p --------------------------------------------------------

c6 <-
  c5 |>
  left_join(sexy1_plotkey) |>
  filter(trt_name %in% c("p", "pcc", "a", "acc"))



# 7. means ----------------------------------------------------------------

c7<-
  c6 |>
  left_join(sexy1_trtkey |> select(trt_name, crop_name), relationship = "many-to-many") |>
  group_by(field_id, sea_name, crop_name, sampledate_ymd) |>
  summarise(across(c(wholeplant_cn), list(mean = ~ mean(.x, na.rm = TRUE),
                                                                    sd   = ~ sd(.x, na.rm = TRUE)))) |>
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.x), NA, .x)))


# 8. combine --------------------------------------------------------------

d8 <-
  a4 |>
  left_join(c7)

# 9. write it -------------------------------------------------------------


d8 |>
  write_xlsx("data/misc/peren-rye-manual-inseason-bio-samp-for-ozan.xlsx")



# 10. make meta data -------------------------------------------------------

ncol <- ncol(d8)

d9 <-
  d8 |>
  filter(!is.na(stem_frac)) |>
  mutate(across(where(is.numeric), ~ round(.x, 2))) |>
  mutate(across(everything(), as.character)) |>
  pivot_longer(everything()) |>
  slice(1:ncol) |>
  mutate(
    value = ifelse(name == "wholeplant_cn_mean", "13.2",
                   ifelse(name == "wholeplant_cn_sd", "0.24", value)),

    desc = case_when(
    name == "crop_name" ~ "Annual (a) or perennial (p) rye",
    name == "field_id" ~ "Shorthand for a unique field in Flakkbjerg, (sexy1, sexy2)",
    name == "sea_name" ~ "Growing season (perennial rye is planted in the winter; 24/25, 25/26)",
    name == "sampledate_ymd" ~ "Date of biomass sample (yyyy-mm-dd)",
    name == "wholeplant_Mg_ha_mean" ~ "Mean biomass over four replications in Mg per ha, hand harvested two 0.25 m2 quadrats per plot",
    name == "wholeplant_Mg_ha_sd" ~ "Standard deviation of biomass over four replications",
    name == "stem_frac" ~ "Fraction of biomass that is vegetative (biomass was separated by hand at one sampling)",
    name == "grain_frac" ~ "Fraction of biomass that is grain (biomass was separated by hand at one sampling)",
    name == "wholeplant_cn_mean" ~ "Mean carbon to nitrogen ratio of whole plant biomass (stems and heads), unitless",
    name == "wholeplant_cn_sd" ~ "Standard deviation of carbon to nitrogen ratio",
    TRUE ~ NA)) |>
  rename(column_name = name, example_value = value) |>
  mutate(dataset = "peren rye, manual bio samp") |>
  select(dataset, everything())

d9  |>
  write_xlsx("data/misc/peren-rye-manual-inseason-bio-samp-for-ozan-METADATA.xlsx")


