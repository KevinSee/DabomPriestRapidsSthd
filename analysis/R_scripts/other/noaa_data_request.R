# Author: Kevin See
# Purpose: pull together some info to help with overshoot analyses
# Created: 12/8/26
# Last Modified: 12/8/26
# Notes:

#-----------------------------------------------------------------
# load needed libraries
library(tidyverse)
library(PITcleanr)
library(sroem)
library(here)
library(writexl)

#-----------------------------------------------------------------
# load data
prepped_all <- tag_summ <- NULL

for(yr in c(2025:2026)) {
  # all detections
  load(here("analysis",
            "data",
            "derived_data",
            "PITcleanr",
            paste0('UC_Steelhead_', yr, '.rda')))

  if(is.null(prepped_all)) {
    prepped_all <- prepped_ch |>
      add_column(spawn_year = yr,
                 .before = 0)

    tag_summ <-
      prepped_ch |>
      filter(user_keep_obs) |>
      summarizeTagData(bio_df |>
                         rename(tag_code = pit_tag)) |>
      relocate(spawn_year,
               .before = 0)

  } else {
    prepped_all <-
      prepped_all |>
      bind_rows(prepped_ch |>
                  add_column(spawn_year = yr,
                             .before = 0))

    tag_summ <-
      tag_summ |>
      bind_rows(prepped_ch |>
                  filter(user_keep_obs) |>
                  summarizeTagData(bio_df |>
                                     rename(tag_code = pit_tag)) |>
                  relocate(spawn_year,
                           .before = 0))
  }
}

# look at which branch each tag was assigned to for spawning
brnch_df = buildNodeOrder(addParentChildNodes(parent_child, configuration)) %>%
  mutate(group = case_when(node == "PRA" ~ "Start",
                           str_detect(path, 'LWE') |
                             node %in% c("CLK") ~ "Wenatchee",
                           str_detect(path, "ENL") ~ "Entiat",
                           str_detect(path, "LMR") ~ "Methow",
                           str_detect(path, "MTB") ~ "Methow",
                           str_detect(path, "OKL") |
                             node %in% c("FST") ~ "Okanogan",
                           str_detect(path, "RIA", negate = T) &
                             str_detect(path, " ") ~ "BelowPriest",
                           node == "WEA" ~ "WellsPool",
                           .default = "Other"
  )) |>
  mutate(group = factor(group,
                        levels = c("Wenatchee",
                                   "Entiat",
                                   "Methow",
                                   "Okanogan",
                                   "BelowPriest",
                                   "WellsPool",
                                   "Start",
                                   "Other")))

tag_summ <-
  tag_summ |>
  left_join(brnch_df,
            by = c("final_node" = "node"))

rm(prepped_ch,
   bio_df,
   configuration,
   parent_child)

# # read in all bio data
# bio_df <-
#   read_rds(here("analysis",
#                 "data",
#                 "derived_data",
#                 "Bio_Data_2011_2026.rds")) |>
#   filter(spawn_year > 2024)
#
# # tag_summ2 <-
# #   prepped_all |>
# #   filter(user_keep_obs) |>
# #   summarizeTagData(bio_df |>
# #                      rename(tag_code = pit_tag)) |>
# #   relocate(spawn_year,
# #            .before = 0) |>
# #   arrange(spawn_year,
# #           tag_code)
#
#
# # read in full genetic summary data
# all_file_nms <-
#   list.files(here("analysis",
#                   "data",
#                   "derived_data"))
#
# gen_files <- all_file_nms[str_detect(all_file_nms, "^Gen")]
# gen_file_nm <-
#   tibble(file_nm = gen_files) |>
#   mutate(all_yrs = str_extract_all(file_nm, "[:digit:]+"),
#          min_yr = pluck(all_yrs, 1)[1],
#          max_yr = pluck(all_yrs, 1)[2],
#          across(ends_with("yr"),
#                 as.numeric)) |>
#   slice_max(max_yr) |>
#   pull(file_nm)
#
# gen_df <-
#   read_rds(here("analysis",
#                 "data",
#                 "derived_data",
#                 gen_file_nm)) |>
#   filter(spawn_year > 2024) |>
#   # drop any row with no PIT tag number
#   filter_out(is.na(pit_tag)) |>
#   # flip any PIT tag that's marked as the "secondary" PIT tag in the bio data
#   left_join(bio_df |>
#               select(primary_pit_tag = pit_tag,
#                      second_pit_tag),
#             by = join_by(pit_tag == second_pit_tag)) |>
#   mutate(across(pit_tag,
#                 ~ case_when(is.na(primary_pit_tag) ~ .,
#                             !is.na(primary_pit_tag) ~ primary_pit_tag,
#                             .default = .))) |>
#   select(-primary_pit_tag)
#
# gen_df
#
# bio_df |>
#   filter(origin == "W") |>
#   tabyl(gsi_assignment,
#         spawn_year) |>
#   adorn_totals("both") |>
#   adorn_percentages("col") |>
#   adorn_pct_formatting()
#
# prepped_all |>
#   filter(str_detect(path, "RIA")) |>
#   select(spawn_year, tag_code) |>
#   distinct() |>
#   left_join(tag_summ,
#             by = join_by(spawn_year,
#                          tag_code)) |>
#   filter(origin == "W") |>
#   tabyl(gsi_assignment,
#         group,
#         spawn_year) |>
#   adorn_totals("both") |>
#   adorn_percentages("row") |>
#   adorn_pct_formatting()
#
#

# add back all detections for each tag
tag_info <-
  tag_summ |>
  select(-tag_detects) |>
  left_join(
    prepped_all |>
      select(spawn_year,
             tag_code,
             tag_detects) |>
      distinct(),
    by = join_by(spawn_year,
                 tag_code)) |>
  select(all_of(names(tag_summ))) |>
  rename(spawn_group = group,
         spawn_detect = max_det) |>
  relocate(spawn_group,
           .after = final_node) |>
  select(-c(min_det,
            start_date,
            event_file,
            event_date,
            release_date,
            event_type,
            node_order))

# get detection probabilities
detect_prob <-
  tag_summ |>
  select(spawn_year) |>
  distinct() |>
  mutate(res = map(spawn_year,
                    .f = function(yr) {
                      query_dabom_results(query_year = yr,
                                          result_type = "detect_summ")
                    })) |>
  unnest(res)


list("Tag Info" = tag_info,
     "Detection" = detect_prob) |>
  write_xlsx(path = here("analysis",
                         "data",
                         "derived_data",
                         "UC_sthd_adult_data.xlsx"))


tag_info |>
  filter(str_detect(tag_detects, "WEA")) |>
  filter(origin == "W") |>
  tabyl(gsi_assignment,
        group,
        spawn_year) |>
  adorn_totals("both") |>
  adorn_percentages("row") |>
  adorn_pct_formatting()
