## ===================== 0) PACKAGES & SETUP =====================
need <- c("tidyverse","readxl","janitor","stringr","glue")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))
theme_set(ggplot2::theme_minimal())

## ===================== DATA ==========================
raw <- readxl::read_excel(
  "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/all_teams_OG_EF_rawdata_longformat_variables_final_qualities_included.xlsx"
)

# Spaltennamen robust machen
df <- raw %>% janitor::clean_names()

## ==========================================
numify <- function(x){
  if (is.numeric(x)) return(x)
  if (is.character(x)) return(suppressWarnings(as.numeric(gsub(",", ".", x))))
  suppressWarnings(as.numeric(x))
}

check_range <- function(x, lo, hi, varname){
  bad_idx <- which(!is.na(x) & (x < lo | x > hi))
  tibble(
    variable = varname,
    n_out_of_range = length(bad_idx),
    example_values = paste(head(x[bad_idx], 5), collapse = ", ")
  )
}

## ===================== UMBENENNEN und SICHERGEHEN =====================
df <- df %>%
  rename(
    id                                   = id,
    sport                                = sport,
    verein                               = verein,
    group                                = group,
    age                                   = age,
    videonr                               = videonr,
    evaluation_o1                         = evaluation_o1,
    evaluation_o2                         = evaluation_o2,
    evaluation_o3                         = evaluation_o3,
    evaluation_o4                         = evaluation_o4,
    evaluation_o5                         = evaluation_o5,
    mean_evaluation_alloptions            = mean_evaluation_alloptions,
    evaluation_best_opt                   = evaluation_best_opt,
    number                                = number,  
    decision                              = decision,
    ttf                                   = ttf,
    ttf_morethanoneoption                 = ttf_morethanoneoption,
    decision_quality_player               = decision_quality_player,
    decision_quality_execution_player     = decision_quality_execution_player,
    experience                            = experience,
    screen_width                          = screen_width,   
    flankereffect                         = flankereffect,
    nl_switchcost                         = nl_switchcost,
    corsi_product_score                   = corsi_product_score
  )

## ===================== TYPEN SETZEN =========================
df <- df %>%
  mutate(
    sport  = sport %>% as.character() %>% stringr::str_trim(),
    verein = verein %>% as.character() %>% stringr::str_trim() %>% toupper(),
    group  = group  %>% as.character() %>% stringr::str_trim() %>% tolower()
  ) %>%
  mutate(
    sport  = factor(sport, levels = c("Volleyball","Ice Hockey")),
    verein = factor(verein, levels = c("DVV","DEB","USC","ASV","PFRONTEN","ECDC","ULM")),
    group  = factor(group, levels = c("experts","novices"),
                    labels = c("Experts","Novices"))
  )

## ===================== TEST & PRÜFUNG =========================
message("===== CHECK SPORT =====")
print(table(df$sport, useNA = "ifany"))


message("===== EINTRÄGE =====")
print(head(unique(as.character(df$sport)), 20))
## ===== Binärvariablen: numeric für Analysen, factor für Plots =====
df <- df %>%
  mutate(
    ttf = as.numeric(ttf),
    ttf_morethanoneoption = as.numeric(ttf_morethanoneoption),
    ttf_names = factor(ttf, levels = c(0,1), labels = c("No_TTF","TTF")),
    ttf_morethanoneoption_names = factor(ttf_morethanoneoption, levels = c(0,1),
                                         labels = c("No_TTF","TTF"))
  )

# 4.3 Numerische Variablen sicher numerisch
num_cols <- c(
  "age","videonr",
  "evaluation_o1","evaluation_o2","evaluation_o3","evaluation_o4","evaluation_o5",
  "mean_evaluation_alloptions","evaluation_best_opt","number","decision",
  "decision_quality_player","decision_quality_execution_player",
  "experience","screen_width",
  "flankereffect","nl_switchcost","corsi_product_score"
)
df <- df %>% mutate(across(all_of(num_cols), numify))

df <- df %>% mutate(id = factor(as.character(id)))

## ===================== RANGE-CHECKS =========================
range_results <- bind_rows(
  check_range(df$evaluation_o1, 1, 10, "evaluation_o1"),
  check_range(df$evaluation_o2, 1, 10, "evaluation_o2"),
  check_range(df$evaluation_o3, 1, 10, "evaluation_o3"),
  check_range(df$evaluation_o4, 1, 10, "evaluation_o4"),
  check_range(df$evaluation_o5, 1, 10, "evaluation_o5"),
  check_range(df$mean_evaluation_alloptions, 1, 10, "mean_evaluation_alloptions"),
  check_range(df$evaluation_best_opt, 1, 10, "evaluation_best_opt"),
  check_range(df$decision, 1, 10, "decision"),
  check_range(df$decision_quality_player, 1, 10, "decision_quality_player"),
  check_range(df$decision_quality_execution_player, 1, 10, "decision_quality_execution_player"),
  check_range(df$number, 1, 5, "number"),
  check_range(df$videonr, 3, 14, "videonr")
)


pos_checks <- bind_rows(
  check_range(df$experience, 0, Inf, "experience"),
  check_range(df$screen_width, 0, Inf, "screen_width")
)

range_results <- bind_rows(range_results, pos_checks)


message("===== RANGE-CHECK =====")
print(range_results)


message("===== FACTOR-LEVELS =====")
lvl_report <- list(
  sport_levels  = levels(df$sport),
  verein_levels = levels(df$verein),
  group_levels  = levels(df$group),
  ttf_levels    = levels(df$ttf),
  ttf_mto_levels= levels(df$ttf_morethanoneoption)
)
print(lvl_report)

# NA-Quoten für Variablen
message("===== NA-CHECK (Auszug) =====")
na_report <- df %>%
  summarise(across(c(id, sport, verein, group, videonr,
                     evaluation_o1:evaluation_o5,
                     mean_evaluation_alloptions, evaluation_best_opt, number, decision,
                     decision_quality_player, decision_quality_execution_player,
                     experience, screen_width,
                     flankereffect, nl_switchcost, corsi_product_score),
                   ~ sum(is.na(.))))
print(na_report)

# Überblick
message("===== OVERVIEW =====")
cat(glue("N Zeilen: {nrow(df)} | N IDs: {n_distinct(df$id)} | Videos: {paste(range(df$videonr, na.rm=TRUE), collapse='–')}\n"))
print(df %>% count(sport))
print(df %>% count(group))
print(df %>% count(verein))

## ===================== OUTPUT ===
readr::write_csv(df, "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned/all_teams_OG_EF_clean_minimal.csv", na = "")
saveRDS(df, "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned/all_teams_OG_EF_clean_minimal.rds")

