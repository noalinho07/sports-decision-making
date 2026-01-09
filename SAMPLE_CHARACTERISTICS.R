## ===================== 0) PACKAGES & SETUP =====================
need <- c("tidyverse","readr","janitor","glue")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))
theme_set(ggplot2::theme_minimal())

## ===================== DATA ==========================
base <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned"
rds_path <- file.path(base, "all_teams_OG_EF_clean_minimal.rds")
csv_path <- file.path(base, "all_teams_OG_EF_clean_minimal.csv")

if (file.exists(rds_path)) {
  df <- readRDS(rds_path)
} else if (file.exists(csv_path)) {
  df <- readr::read_csv(csv_path, show_col_types = FALSE) %>%
    mutate(
      sport = factor(sport, levels = c("Volleyball","Eishockey")),
      group = factor(group, levels = c("Experts","Novices"))
    )
} else {
  stop("Kein Datensatz gefunden. Bitte exportiertes RDS/CSV in '.../cleaned' prüfen.")
}

df_age <- df %>% filter(!is.na(age), !is.na(sport), !is.na(group))

## ===================== SAMPLE CHARACTERISTICS =====================

library(dplyr)
library(glue)

# Helper: erstes Non-NA Element (falls alles NA -> NA)
first_non_na <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA else x[1]
}

# Helper: sicher über mehrere Kandidatenspalten koaleszieren (falls keine da -> NA)
safe_unify <- function(data, candidates) {
  present <- intersect(names(data), candidates)
  if (length(present) == 0) return(rep(NA, nrow(data)))
  out <- data[[present[1]]]
  if (length(present) > 1) {
    for (nm in present[-1]) out <- dplyr::coalesce(out, data[[nm]])
  }
  out
}

# Kandidatennamen für optionale Variablen
yrs_cols    <- c("years_experience","sport_experience_years","experience_years","years_training","practice_years")
team_cols   <- c("team","team_id","teamname","team_name")
club_cols   <- c("club","verein","club_id","verein_id","club_name","verein_name")
screen_cols <- c("screen_width_px","screen_width_mm","screen_size_inch","laptop_screen_width","screen_width")

# Vereinheitlichte (optionale) Spalten anlegen
df_unified <- df %>%
  mutate(
    years_exp_unified   = safe_unify(., yrs_cols),
    team_unified        = safe_unify(., team_cols),
    club_unified        = safe_unify(., club_cols),
    screen_unified      = safe_unify(., screen_cols)
  )

# Personenebene (ein Datensatz pro id)
people <- df_unified %>%
  filter(!is.na(id)) %>%
  group_by(id) %>%
  summarise(
    sport       = first_non_na(sport),
    group       = first_non_na(group),
    age         = suppressWarnings(as.numeric(first_non_na(age))),
    years_exp   = suppressWarnings(as.numeric(first_non_na(years_exp_unified))),
    team        = first_non_na(team_unified),
    club        = first_non_na(club_unified),
    screen      = suppressWarnings(as.numeric(first_non_na(screen_unified))),
    .groups = "drop"
  ) %>%
  # Droppe Personen ohne Sport/Gruppe, damit Tabellen sauber sind
  filter(!is.na(sport), !is.na(group))

## --------------------- 1) Gesamtanzahl ---------------------
N_total <- nrow(people)
cat(glue("\nTotal athletes (N): {N_total}\n"))

## --------------------- 2) n pro Sportart -------------------
by_sport <- people %>% count(sport, name = "n")
cat("\nBy sport:\n"); print(by_sport)

## --------------------- 3) n Expertise × Sport ---------------
by_sport_group <- people %>% count(sport, group, name = "n")
cat("\nBy sport × expertise:\n"); print(by_sport_group)

## --------------------- 4) Teams & Vereine pro Sport ---------
has_team  <- any(!is.na(people$team))
has_club  <- any(!is.na(people$club))

if (has_team) {
  teams_per_sport <- people %>%
    filter(!is.na(team)) %>%
    group_by(sport) %>%
    summarise(n_teams = n_distinct(team), .groups = "drop")
  cat("\nDistinct teams per sport:\n"); print(teams_per_sport)
} else {
  cat("\n[Info] No team column detected or all values NA; skipping team counts.\n")
}

if (has_club) {
  clubs_per_sport <- people %>%
    filter(!is.na(club)) %>%
    group_by(sport) %>%
    summarise(n_clubs = n_distinct(club), .groups = "drop")
  cat("\nDistinct clubs per sport:\n"); print(clubs_per_sport)
} else {
  cat("\n[Info] No club column detected or all values NA; skipping club counts.\n")
}

## --------------------- 5) Alter: Gesamt ---------------------
age_overall <- people %>%
  summarise(
    n      = sum(!is.na(age)),
    mean   = mean(age, na.rm = TRUE),
    sd     = sd(age, na.rm = TRUE),
    min    = min(age, na.rm = TRUE),
    max    = max(age, na.rm = TRUE)
  )
cat("\nAge overall (years):\n"); print(age_overall)

## --------------------- 6) Alter: Subgruppen -----------------
age_by_group <- people %>%
  group_by(sport, group) %>%
  summarise(
    n    = sum(!is.na(age)),
    mean = mean(age, na.rm = TRUE),
    sd   = sd(age, na.rm = TRUE),
    .groups = "drop"
  )
cat("\nAge by sport × expertise (years):\n"); print(age_by_group)

## --------------------- 7) Sporterfahrung (falls vorhanden) --
if (any(!is.na(people$years_exp))) {
  exp_overall <- people %>%
    summarise(
      n    = sum(!is.na(years_exp)),
      mean = mean(years_exp, na.rm = TRUE),
      sd   = sd(years_exp, na.rm = TRUE),
      min  = min(years_exp, na.rm = TRUE),
      max  = max(years_exp, na.rm = TRUE)
    )
  exp_by_group <- people %>%
    group_by(sport, group) %>%
    summarise(
      n    = sum(!is.na(years_exp)),
      mean = mean(years_exp, na.rm = TRUE),
      sd   = sd(years_exp, na.rm = TRUE),
      .groups = "drop"
    )
  cat("\nYears of sport experience (overall):\n"); print(exp_overall)
  cat("\nYears of sport experience by sport × expertise:\n"); print(exp_by_group)
} else {
  cat("\n[Info] No (usable) sport-experience column detected; skipping experience summaries.\n")
}

## --------------------- 8) Screen-Breite (falls vorhanden) ----
if (any(!is.na(people$screen))) {
  scr_overall <- people %>%
    summarise(
      n    = sum(!is.na(screen)),
      mean = mean(screen, na.rm = TRUE),
      sd   = sd(screen, na.rm = TRUE),
      min  = min(screen, na.rm = TRUE),
      max  = max(screen, na.rm = TRUE)
    )
  cat("\nLaptop screen width (units as in your data):\n"); print(scr_overall)
} else {
  cat("\n[Info] No (usable) screen-width column detected; skipping screen summaries.\n")
}

## --------------------- 9) Kurze, druckfertige Tabellen -------

# (a) Kopfzahlen
tab_counts <- by_sport %>%
  rename(n_sport = n) %>%
  left_join(by_sport_group %>% tidyr::pivot_wider(names_from = group, values_from = n),
            by = "sport")

cat("\n=== Summary table: counts ===\n"); print(tab_counts)

# (b) Altersübersicht (Methodenteil)
tab_age <- age_overall %>%
  mutate(spec = "Overall") %>%
  select(spec, n, mean, sd, min, max) %>%
  bind_rows(
    age_by_group %>%
      mutate(spec = paste(sport, group, sep = " – ")) %>%
      select(spec, n, mean, sd) %>%
      mutate(min = NA_real_, max = NA_real_)
  )

cat("\n=== Summary table: age (overall + subgroups) ===\n")
print(tab_age)



