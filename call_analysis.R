# 1. Load packages
library(tidyverse)  # includes dplyr, stringr, readr, ggplot2, tidyr, purrr, tibble, forcats, lubridate
library(conflicted)
library(janitor)    # clean_names()

# 2. Makes conflicts explicit:
conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
conflict_prefer("clean_names", "janitor")

# 3. Import CSV files (adjust file names if needed)
df_users   <- readr::read_csv("rc_users_20251105.csv", show_col_types = FALSE)
df_callog  <- readr::read_csv("CallLog_20251106-172405.csv", show_col_types = FALSE)

# 3. Clean column names -> snake_case
df_users  <- janitor::clean_names(df_users)
df_callog <- janitor::clean_names(df_callog)

# ---- E.164 conversion (US) ----
to_e164_us <- function(x) {
  x <- stringr::str_replace_all(x, "[^0-9]", "")                 # keep digits only
  dplyr::case_when(
    stringr::str_starts(x, "1") & nchar(x) == 11 ~ paste0("+", x),  # 1XXXXXXXXXX
    nchar(x) == 10                              ~ paste0("+1", x),   # area+number
    TRUE                                        ~ NA_character_      # anything else -> NA
  )
}

# ---- Date conversion (YYYY-MM-DD) ----
fix_date_format <- function(x) {
  x %>%
    lubridate::mdy() %>%       # parse MM/DD/YY or MM/DD/YYYY
    as.character()             # return clean YYYY-MM-DD
}

# keep only purchased > 0
df_callog_non_zero <- dplyr::filter(df_callog, purchased > 0)

# Convert `date` column to YYYY-MM-DD
df_callog_non_zero <- df_callog_non_zero %>%
  dplyr::mutate(date = fix_date_format(date))

# Overwrite the 'from' column directly (calls)
df_callog_e164 <- df_callog_non_zero %>%
  dplyr::mutate(from = to_e164_us(from))

# Overwrite the 'direct_number' column directly (users)
df_users_e164 <- df_users %>%
  dplyr::mutate(direct_number = to_e164_us(direct_number))

#  Insert department between name and date
df_callog_e164 <- df_callog_e164 %>%
  dplyr::mutate(department = NA_character_) %>%   # add empty column
  dplyr::relocate(department, .after = name)      # move it after 'name'

# Start from your stage-2 copy
df_callog_departments <- df_callog_e164

# Function: fill department in call log from users; if user dept empty, use the number itself
assign_departments <- function(calls, users) {
  # reference table: one row per direct_number
  users_ref <- users %>%
    dplyr::mutate(dept_user = dplyr::na_if(department, "")) %>%   # "" -> NA
    dplyr::distinct(direct_number, .keep_all = TRUE) %>%          # avoid many-to-many
    dplyr::select(direct_number, dept_user)
  
  calls %>%
    dplyr::left_join(users_ref, by = c("from" = "direct_number")) %>%
    dplyr::mutate(
      # only fill when call's department is empty/NA
      department = dplyr::if_else(
        is.na(dplyr::na_if(department, "")),
        # prefer user's dept; if missing, fall back to the number itself
        dplyr::coalesce(dept_user, from),
        department
      )
    ) %>%
    dplyr::select(-dept_user)
}

# Apply it
df_callog_departments <- assign_departments(df_callog_departments, df_users_e164)

#  Department Spending Summary
df_department_totals <- df_callog_departments %>%
  dplyr::group_by(department) %>%
  dplyr::summarise(
    total_spend = sum(purchased, na.rm = TRUE),
    call_count  = dplyr::n(),
    avg_spend   = mean(purchased, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::arrange(dplyr::desc(total_spend))

# keep only total_spend >= 5
df_department_totals <- dplyr::filter(df_department_totals, total_spend >= 5)

# Export a df_department_totals as a csv
write.csv(df_department_totals, "df_dept_totals.csv", row.names = FALSE)   

# (optional) quick peek
if (interactive()) {
  # View(df_users_e164)
  # View(df_callog_e164)
  View(df_callog_departments)
  View(df_department_totals)
}

# ---- 1) Labeled Department Spend (no top slicing) ----
plot_spend <- df_department_totals %>%
  dplyr::mutate(
    department = tidyr::replace_na(department, "(Unknown)"),
    department = forcats::fct_reorder(department, total_spend)
  )

p_spend <- ggplot2::ggplot(plot_spend, ggplot2::aes(x = department, y = total_spend)) +
  ggplot2::geom_col() +
  ggplot2::geom_text(ggplot2::aes(label = scales::dollar(total_spend)),
                     hjust = -0.1, size = 3) +
  ggplot2::coord_flip(ylim = c(0, max(plot_spend$total_spend) * 1.15)) +
  ggplot2::scale_y_continuous(labels = scales::dollar_format()) +
  ggplot2::labs(title = "Department Intenatinal Calls Totals",
                x = "Department", y = "Total Spend") +
  ggplot2::theme_minimal(base_size = 12)

ggplot2::ggsave("department_totals.png", p_spend, width = 9, height = 6, dpi = 150)