## ===================== 0) PACKAGES & SETUP =====================
need <- c(
  "tidyverse","readr","janitor","glue",
  "car",         
  "MVN",         
  "biotools",    
  "rstatix",     
  "effectsize",  
  "emmeans",     
  "broom",
  "welchADF"
)
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))
theme_set(ggplot2::theme_minimal())


## ===================== 1) DATEN LADEN ==========================
base <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned"
rds_path <- file.path(base, "all_teams_OG_EF_clean_minimal.rds")
csv_path <- file.path(base, "all_teams_OG_EF_clean_minimal.csv")

if (file.exists(rds_path)) {
  df <- readRDS(rds_path)
} else if (file.exists(csv_path)) {
  df <- readr::read_csv(csv_path, show_col_types = FALSE)
} else stop("Kein Datensatz gefunden.")


df <- df %>%
  mutate(
    sport = factor(sport, levels = c("Volleyball","Ice Hockey")),
    group = factor(group, levels = c("Experts","Novices"))
  )

## ===================== 2) PERSON-EBENE FÜR EF ==================
first_non_na <- function(x) dplyr::first(na.omit(x))

df_person <- df %>%
  group_by(id, sport, group) %>%
  summarise(
    corsi_product_score = first_non_na(corsi_product_score),
    flankereffect       = first_non_na(flankereffect),
    nl_switchcost       = first_non_na(nl_switchcost),
    .groups = "drop"
  )

EFs <- c("corsi_product_score","flankereffect","nl_switchcost")
dat <- df_person %>%
  filter(!if_any(all_of(EFs), is.na)) %>%
  filter(!is.na(sport), !is.na(group)) %>%
  droplevels()

cat(glue("N Personen (für MANOVA, vollständige EF): {nrow(dat)}\n"))


## ===================== 3) ANNAHMEN PRÜFEN ======================
# 3.1 Multikollinearität
cat("\n--- Korrelationsmatrix EF ---\n")
print(round(cor(dat[EFs]), 3))

# 3.2 Multivariate Ausreißer (Mahalanobis, p < .001)
y <- as.matrix(dat[EFs])
center <- colMeans(y); covar <- cov(y)
md <- mahalanobis(y, center, covar)
cut <- qchisq(0.999, df = length(EFs))  # streng
dat$md_flag <- md > cut
cat(glue("\nMahalanobis-Ausreißer (p<.001): {sum(dat$md_flag)}\n"))

# falls ich Ausreißer entfernen möchte: dat <- dat[!dat$md_flag, ]

# 3.4 Homogenität der Kovarianzmatrizen (Box's M)
cat("\n--- Box's M (Homogenität der Kovarianzmatrizen) ---\n")
cell <- interaction(dat$sport, dat$group, drop = TRUE)
print(biotools::boxM(dat[EFs], grouping = cell))

# 3.5 Varianzhomogenität univariat (Levene je DV; 2×2-Design)
cat("\n--- Levene-Tests je DV (Faktor: Sport×Gruppe) ---\n")
for (dv in EFs){
  lv <- rstatix::levene_test(reformulate("interaction(sport,group)", dv), data = dat)
  cat(glue("\n{dv}:\n")); print(lv)
}

## ===================== 4) MANOVA ================================
mv_fit <- manova(as.matrix(dat[EFs]) ~ sport * group, data = dat)

cat("\n=== MANOVA: Wilks  ===\n")
print(summary(mv_fit, test = "Wilks"))


## ===================== 5) UNIVARIATE ANOVAs ==========
# Univariate Tests pro DV mit Effektgrößen + EMMeans
univ_models <- lapply(EFs, function(dv){
  form <- as.formula(paste(dv, "~ sport * group"))
  aov(form, data = dat)
})
names(univ_models) <- EFs

cat("\n=== UNIVARIATE ANOVAs (Type I; für unbalancierte Daten erwäge Type II/III) ===\n")
lapply(names(univ_models), function(dv){
  cat(glue("\n-- {dv} --\n"))
  fit <- univ_models[[dv]]
  print(summary(fit))
  # partielle Eta^2 aus car::Anova(Type II) (robuster bei Ungleichgewichten)
  fit_lm <- lm(as.formula(paste(dv,"~ sport*group")), data = dat)
  a2 <- car::Anova(fit_lm, type = 2)
  cat("Type II (car::Anova) + part. eta^2:\n")
  print(a2)
  print(effectsize::eta_squared(a2, partial = TRUE))
})


# Bevorzuge Binarys
options(install.packages.check.source = "no")

# Dependencies für emmeans
bin_urls <- c(
  "https://cran.r-project.org/bin/macosx/contrib/4.1/mvtnorm_1.1-3.tgz",
  "https://cran.r-project.org/bin/macosx/contrib/4.1/numDeriv_2016.8-1.1.tgz",
  "https://cran.r-project.org/bin/macosx/contrib/4.1/estimability_1.4.1.tgz"
)

for (u in bin_urls) {
  install.packages(u, repos = NULL, type = "binary")
}

# emmeans Binary
install.packages(
  "https://cran.r-project.org/bin/macosx/contrib/4.1/emmeans_1.8.6.tgz",
  repos = NULL, type = "binary"
)

library(emmeans)

# Nur für die DVs mit signifikanten Effekten
for (dv in c("corsi_product_score", "flankereffect")) {
  fit_lm <- lm(as.formula(paste(dv,"~ sport*group")), data = dat)
  em <- emmeans(fit_lm, ~ sport*group)
  
  cat(glue("\n=== EMMeans für {dv} (Sport × Gruppe) ===\n"))
  print(em)
  
  cat("\n--- Paarweise Vergleiche (Tukey) ---\n")
  print(pairs(em, adjust = "tukey"))
  
  # Einfache Effekte: Gruppen innerhalb jeder Sportart
  cat("\n--- Gruppen innerhalb jeder Sportart ---\n")
  print(emmeans(fit_lm, pairwise ~ group | sport, adjust = "bonferroni"))
  
  # Einfache Effekte: Sportarten innerhalb jeder Gruppe
  cat("\n--- Sportarten innerhalb jeder Gruppe ---\n")
  print(emmeans(fit_lm, pairwise ~ sport | group, adjust = "bonferroni"))
}



library(dplyr)

ef_sport_summary <- dat %>%
  group_by(sport) %>%
  summarise(
    n = n(),
    wm_M  = mean(corsi_product_score, na.rm = TRUE),
    wm_SD = sd(corsi_product_score, na.rm = TRUE),
    inh_M = mean(flankereffect, na.rm = TRUE),
    inh_SD = sd(flankereffect, na.rm = TRUE),
    flex_M = mean(nl_switchcost, na.rm = TRUE),
    flex_SD = sd(nl_switchcost, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~round(., 2)))

ef_sport_summary


ef_expertise_summary <- dat %>%
  group_by(group) %>%
  summarise(
    n = n(),
    wm_M  = mean(corsi_product_score, na.rm = TRUE),
    wm_SD = sd(corsi_product_score, na.rm = TRUE),
    inh_M = mean(flankereffect, na.rm = TRUE),
    inh_SD = sd(flankereffect, na.rm = TRUE),
    flex_M = mean(nl_switchcost, na.rm = TRUE),
    flex_SD = sd(nl_switchcost, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~round(., 2)))

ef_expertise_summary
