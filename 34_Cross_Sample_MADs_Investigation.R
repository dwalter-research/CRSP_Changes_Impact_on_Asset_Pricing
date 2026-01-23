# Combine the results of the portfolio sorts


# Packages and Options ----------------------------------------------------
library(tidyverse)
library(RSQLite)
library(RPostgres)
library(arrow)


# Databases ---------------------------------------------------------------
# Comparison database for results
data_crsp_changes <- dbConnect(SQLite(), 
                               "Data/data_crsp_changes.sqlite", 
                               extended_types = TRUE)

setup_grid <- read_feather("Data/cluster_grid.feather")


# MADs SIZ_SIZ vs CIZ_CIZ -------------------------------------------------
mad_full_timeseries <- dbReadTable(data_crsp_changes, "mad_full_timeseries")
mad_full_crosssection <- dbReadTable(data_crsp_changes, "mad_full_crosssection")

# Investigate missing obs
# any(mad_full_crosssection$missing_matches > 0)
# 
# mad_full_crosssection |> 
#   filter(missing_matches > 0) |> pull(sorting_variable) |> unique()
# 
# mad_full_timeseries |> 
#   filter(missing_matches > 0) |> pull(month) |> unique()

mad_full_crosssection |> 
  group_by(sorting_variable) |> 
  summarize(mad_top = quantile(mad, 0.95),
            mad_bottom = quantile(mad, 0.1),
            mad = mean(mad),
            .groups = "drop") |> 
  arrange(desc(mad))

mad_full_crosssection |> 
  left_join(setup_grid |> mutate(ID = as.character(ID)) |> select(-sorting_variable), join_by("ID")) |> 
  group_by(sorting_variable) |> 
  summarize(mad_ew = mean(mad[value_weighted == FALSE]),
            mad_vw = mean(mad[value_weighted == TRUE]),,
            .groups = "drop") |> 
  arrange(desc(mad_vw))

mad_full_crosssection |> 
  group_by(sorting_variable) |> 
  summarize(mad = mean(mad),
            .groups = "drop") |> 
  ggplot(aes(x = reorder(sorting_variable, (mad)), y = mad)) +
  geom_bar(stat = "identity") +
  coord_flip()

# Time series
mad_full_timeseries |> 
  group_by(month) |> 
  summarize(mad = mean(mad),
            .groups = "drop") |> 
  ggplot(aes(x = month, y = mad)) +
  geom_line()

# MADs SIZ_SIZ vs SIZ_CIZ -------------------------------------------------
mad_ret_only_timeseries <- dbReadTable(data_crsp_changes, "mad_ret_only_timeseries")
mad_ret_only_crosssection <- dbReadTable(data_crsp_changes, "mad_ret_only_crosssection")

# Investigate missing obs
# any(mad_full_crosssection$missing_matches > 0)
# 
# mad_full_crosssection |> 
#   filter(missing_matches > 0) |> pull(sorting_variable) |> unique()
# 
# mad_full_timeseries |> 
#   filter(missing_matches > 0) |> pull(month) |> unique()

mad_ret_only <- mad_ret_only_crosssection |> 
  group_by(sorting_variable) |> 
  summarize(mad = mean(mad),
            .groups = "drop")

mad_ret_only |> 
  arrange(desc(mad))

mad_ret_only_crosssection |> 
  left_join(setup_grid |> mutate(ID = as.character(ID)) |> select(-sorting_variable), join_by("ID")) |> 
  group_by(sorting_variable) |> 
  summarize(mad_ew = mean(mad[value_weighted == FALSE]),
            mad_vw = mean(mad[value_weighted == TRUE]),,
            .groups = "drop") |> 
  arrange(desc(mad_vw))

# Time series
mad_ret_only_timeseries |> 
  group_by(month) |> 
  summarize(mad = mean(mad),
            .groups = "drop") |> 
  ggplot(aes(x = month, y = mad)) +
  geom_line()


# MADs SIZ_SIZ vs CIZ_SIZ -------------------------------------------------
mad_sv_only_timeseries <- dbReadTable(data_crsp_changes, "mad_sv_only_timeseries")
mad_sv_only_crosssection <- dbReadTable(data_crsp_changes, "mad_sv_only_crosssection")

# Investigate missing obs
# any(mad_full_crosssection$missing_matches > 0)
# 
# mad_full_crosssection |> 
#   filter(missing_matches > 0) |> pull(sorting_variable) |> unique()
# 
# mad_full_timeseries |> 
#   filter(missing_matches > 0) |> pull(month) |> unique()

mad_sv_only <- mad_sv_only_crosssection |> 
  group_by(sorting_variable) |> 
  summarize(mad = mean(mad),
            .groups = "drop")

mad_sv_only |> 
  arrange(desc(mad))

mad_sv_only_crosssection |> 
  left_join(setup_grid |> mutate(ID = as.character(ID)) |> select(-sorting_variable), join_by("ID")) |> 
  group_by(sorting_variable) |> 
  summarize(mad_ew = mean(mad[value_weighted == FALSE]),
            mad_vw = mean(mad[value_weighted == TRUE]),,
            .groups = "drop") |> 
  arrange(desc(mad_vw))

# Time series
mad_sv_only_timeseries |> 
  group_by(month) |> 
  summarize(mad = mean(mad),
            .groups = "drop") |> 
  ggplot(aes(x = month, y = mad)) +
  geom_line()


# Ret and SV impact -------------------------------------------------------
impact_comparison <- mad_sv_only |> 
  rename(sv_mad = mad) |> 
  full_join(mad_ret_only |> 
              rename(ret_mad = mad),
            join_by(sorting_variable)) |> 
  left_join(mad_full |> 
              rename(full_mad = mad),
            join_by(sorting_variable))

impact_comparison |> 
  arrange(desc(full_mad))

impact_comparison |> 
  select(-full_mad) |> 
  pivot_longer(cols = sv_mad:ret_mad,
               names_to = "type",
               values_to = "mad") |> 
  ggplot(aes(x = reorder(sorting_variable, (mad)), y = mad, fill = type)) +
  geom_bar(position = "stack", stat = "identity") +
  coord_flip()
  
impact_comparison |> 
  select(-full_mad) |> 
  pivot_longer(cols = sv_mad:ret_mad,
               names_to = "type",
               values_to = "mad") |> 
  ggplot(aes(x = reorder(sorting_variable, (mad)), y = mad, fill = type)) +
  geom_bar(position = "fill", stat = "identity") +
  coord_flip() +
  geom_hline(yintercept = 0.5)


# Save and disconnect -----------------------------------------------------
# Disconnect
dbDisconnect(data_nse_comparison)
