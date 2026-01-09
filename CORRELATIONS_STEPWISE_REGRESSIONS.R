## ===================== PACKAGES & SETUP =====================
need <- c("tidyverse","readr","janitor","glue","broom")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))
theme_set(ggplot2::theme_minimal())

## ===================== DATA ==========================
base     <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/cleaned"
rds_path <- file.path(base, "all_teams_OG_EF_clean_minimal.rds")
csv_path <- file.path(base, "all_teams_OG_EF_clean_minimal.csv")

if (file.exists(rds_path)) {
  df <- readRDS(rds_path)
} else if (file.exists(csv_path)) {
  df <- readr::read_csv(csv_path, show_col_types = FALSE)
} else {
  stop("Kein Datensatz gefunden. Bitte exportiertes RDS/CSV in '.../cleaned' prüfen.")
}

## ____________ ##
df <- df %>%
  mutate(
    sport = case_when(
      sport %in% c("Volleyball","volleyball") ~ "Volleyball",
      sport %in% c("Eishockey","Ice Hockey","ice hockey","ice_hockey","Hockey") ~ "Ice Hockey",
      TRUE ~ as.character(sport)
    ),
    sport = factor(sport, levels = c("Volleyball","Ice Hockey")),
    group = case_when(
      group %in% c("Experts","experts","Expert") ~ "Experts",
      group %in% c("Novices","novices","Novice") ~ "Novices",
      TRUE ~ as.character(group)
    ),
    group = factor(group, levels = c("Experts","Novices"))
  )

## ===================== PERSON-AGGREGATION =========
first_non_na <- function(x) dplyr::first(na.omit(x))

df_person <- df %>%
  dplyr::group_by(id, sport, group) %>%
  dplyr::summarise(
    # ----- Decision-Making:  -----
    quality_first_option   = mean(evaluation_o1, na.rm = TRUE),
    quality_all_options    = mean(mean_evaluation_alloptions, na.rm = TRUE),
    quality_decision       = mean(decision, na.rm = TRUE),
    num_options            = mean(number, na.rm = TRUE),
    ttf_freq               = mean(ttf, na.rm = TRUE),                       
    ttf_morethanoneoption  = mean(ttf_morethanoneoption, na.rm = TRUE),     
    n_videos               = sum(!is.na(videonr)),
    # ----- Executive Functions: -----
    flankereffect          = first_non_na(flankereffect),
    nl_switchcost          = first_non_na(nl_switchcost),
    corsi_product_score    = first_non_na(corsi_product_score),
    .groups = "drop"
  )


## ===================== VARIABLES ======================
efs <- c("flankereffect","nl_switchcost","corsi_product_score")

# Correlations/Regressions
dms <- c("quality_first_option","quality_all_options","quality_decision","num_options","ttf_freq")

# DESCRIPTIVES extra:
dm_extra_desc <- c("ttf_morethanoneoption")

# DESCRIPTIVES TOTAL LIST:
vars_all <- c("age", efs, dms, dm_extra_desc)


## ===========================================
round_nums <- function(df, digits = 3) {
  num_cols <- names(df)[sapply(df, is.numeric)]
  dplyr::mutate(df, dplyr::across(all_of(num_cols), ~ round(.x, digits)))
}

desc_fun <- function(x){
  c(
    N      = sum(!is.na(x)),
    M      = mean(x, na.rm = TRUE),
    SD     = sd(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    Min    = suppressWarnings(min(x, na.rm = TRUE)),
    Max    = suppressWarnings(max(x, na.rm = TRUE))
  )
}







## ===================== DESCRIPTIVES =========================
vars_present <- intersect(vars_all, names(df_person))
num_vars <- vars_present[sapply(df_person[vars_present], function(x) is.numeric(x) || is.logical(x))]

# (A) Total
descriptives_overall <- df_person %>%
  tidyr::pivot_longer(all_of(num_vars), names_to = "variable", values_to = "value") %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    N = sum(!is.na(value)),
    M = mean(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    Median = median(value, na.rm = TRUE),
    Min = suppressWarnings(min(value, na.rm = TRUE)),
    Max = suppressWarnings(max(value, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::arrange(variable)

# (B) Sport
descriptives_by_sport <- df_person %>%
  tidyr::pivot_longer(all_of(num_vars), names_to = "variable", values_to = "value") %>%
  dplyr::group_by(sport, variable) %>%
  dplyr::summarise(
    N = sum(!is.na(value)),
    M = mean(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    Median = median(value, na.rm = TRUE),
    Min = suppressWarnings(min(value, na.rm = TRUE)),
    Max = suppressWarnings(max(value, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::arrange(variable, sport)

# (C) Sport × Expertise
descriptives_by_sport_group <- df_person %>%
  tidyr::pivot_longer(all_of(num_vars), names_to = "variable", values_to = "value") %>%
  dplyr::group_by(sport, group, variable) %>%
  dplyr::summarise(
    N = sum(!is.na(value)),
    M = mean(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    Median = median(value, na.rm = TRUE),
    Min = suppressWarnings(min(value, na.rm = TRUE)),
    Max = suppressWarnings(max(value, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  dplyr::arrange(variable, sport, group)

# (D) Table for Sport (by Expertise)
descriptives_volleyball <- descriptives_by_sport_group %>%
  dplyr::filter(sport == "Volleyball") %>%
  dplyr::select(group, variable, N, M, SD, Median, Min, Max)

descriptives_icehockey <- descriptives_by_sport_group %>%
  dplyr::filter(sport == "Ice Hockey") %>%
  dplyr::select(group, variable, N, M, SD, Median, Min, Max)

# (E) Rounded Numbers
descriptives_overall_r        <- round_nums(descriptives_overall)
descriptives_by_sport_r       <- round_nums(descriptives_by_sport)
descriptives_by_sport_group_r <- round_nums(descriptives_by_sport_group)
descriptives_volleyball_r     <- round_nums(descriptives_volleyball)
descriptives_icehockey_r      <- round_nums(descriptives_icehockey)

# (F) Output
cat("\n===== DESCRIPTIVES — OVERALL =====\n");               print(descriptives_overall_r, n = Inf)
cat("\n===== DESCRIPTIVES — BY SPORT =====\n");             print(descriptives_by_sport_r, n = Inf)
cat("\n===== DESCRIPTIVES — BY SPORT × EXPERTISE =====\n");     print(descriptives_by_sport_group_r, n = Inf)
cat("\n===== DESCRIPTIVES — VOLLEYBALL (by EXPERTISE) =====\n");print(descriptives_volleyball_r, n = Inf)
cat("\n===== DESCRIPTIVES — ICE HOCKEY (by EXPERTISE) =====\n");print(descriptives_icehockey_r, n = Inf)









## ===================== Correlations ========================
dat_cor <- df_person %>% select(all_of(efs), all_of(dms))
sd_vec  <- sapply(dat_cor, sd, na.rm = TRUE)
zero_or_na_vars <- names(sd_vec[is.na(sd_vec) | sd_vec == 0])

cat("\n===== ZERO-VARIANCE CHECK =====\n"); print(round(sd_vec, 6))
if (length(zero_or_na_vars)) {
  cat("\nFolgende Variablen haben sd = 0 oder nur NA und werden entfernt:\n"); print(zero_or_na_vars)
  dat_cor_use <- dat_cor %>% select(-all_of(zero_or_na_vars))
  efs_use <- intersect(efs, names(dat_cor_use))
  dms_use <- intersect(dms, names(dat_cor_use))
} else {
  dat_cor_use <- dat_cor
  efs_use <- efs; dms_use <- dms
}

## (A) EF × DM Correlation Matrix
cor_mat <- cor(dat_cor_use, use = "pairwise.complete.obs", method = "pearson")
cor_ef_dm <- cor_mat[efs_use, dms_use, drop = FALSE]
cat("\n===== CORRELATION MATRIX (Pearson) — EF × DM =====\n"); print(round(cor_ef_dm, 3))

## (B) Pairwise Correlations (r, p, n, 95%-CI)
pairwise_cor <- function(data, xs, ys) {
  out <- list()
  for (x in xs) for (y in ys) {
    if (!(x %in% names(data)) || !(y %in% names(data))) next
    sub <- data[, c(x,y)]
    sub <- sub[complete.cases(sub), , drop = FALSE]
    if (nrow(sub) >= 3 && sd(sub[[x]]) > 0 && sd(sub[[y]]) > 0) {
      ct <- suppressWarnings(cor.test(sub[[x]], sub[[y]], method = "pearson"))
      out[[length(out)+1]] <- tibble::tibble(
        EF = x, DM = y,
        r = unname(ct$estimate),
        p = ct$p.value,
        n = nrow(sub),
        conf_low = ct$conf.int[1],
        conf_high = ct$conf.int[2]
      )
    } else {
      out[[length(out)+1]] <- tibble::tibble(
        EF = x, DM = y, r = NA_real_, p = NA_real_, n = nrow(sub),
        conf_low = NA_real_, conf_high = NA_real_
      )
    }
  }
  dplyr::bind_rows(out)
}

cor_table <- pairwise_cor(dat_cor_use, efs_use, dms_use) %>% arrange(EF, DM)
cat("\n===== PAIRWISE CORRELATIONS (EF × DM) =====\n")
print(cor_table %>% mutate(r = round(r,3), p = signif(p,3),
                           conf_low = round(conf_low,3), conf_high = round(conf_high,3)),
      n = Inf, width = Inf)

## (C) Total Correlation Matrix
vars_use <- c("corsi_product_score","flankereffect","nl_switchcost",
              "quality_first_option","quality_all_options","quality_decision",
              "num_options","ttf_freq")
vars_use <- intersect(vars_use, names(dat_cor_use))
stopifnot(length(vars_use) >= 2)

cor_mat_full <- cor(dat_cor_use[, vars_use, drop = FALSE],
                    use = "pairwise.complete.obs", method = "pearson")
cat("\n===== CORRELATIONMATRIX (Pearson) — FULL =====\n"); print(round(cor_mat_full, 3))

## (D) Formatted Pairs (r + stars + 95%-CI)
pairwise_cor_generic <- function(data, vars) {
  out <- vector("list", length = choose(length(vars), 2)); idx <- 0
  for (i in seq_len(length(vars)-1)) for (j in (i+1):length(vars)) {
    x <- vars[i]; y <- vars[j]
    sub <- data[, c(x, y)]
    sub <- sub[complete.cases(sub), , drop = FALSE]
    if (nrow(sub) >= 3 && sd(sub[[x]]) > 0 && sd(sub[[y]]) > 0) {
      ct <- suppressWarnings(cor.test(sub[[x]], sub[[y]], method = "pearson"))
      idx <- idx + 1
      out[[idx]] <- tibble(
        var1 = x, var2 = y,
        r = unname(ct$estimate),
        p = ct$p.value,
        n = nrow(sub),
        conf_low = ct$conf.int[1],
        conf_high = ct$conf.int[2]
      )
    } else {
      idx <- idx + 1
      out[[idx]] <- tibble(var1 = x, var2 = y, r = NA_real_, p = NA_real_, n = nrow(sub),
                           conf_low = NA_real_, conf_high = NA_real_)
    }
  }
  bind_rows(out)
}

stars <- function(p){
  ifelse(is.na(p), "",
         ifelse(p < .001, "***",
                ifelse(p < .01,  "**",
                       ifelse(p < .05,  "*", ""))))
}

cor_table_full <- pairwise_cor_generic(dat_cor_use, vars_use) %>%
  arrange(var1, var2)
cor_table_fmt <- cor_table_full %>%
  mutate(
    r_fmt = ifelse(is.na(r), "", sprintf("%.2f", r)),
    r_ci  = ifelse(is.na(r), "", paste0(r_fmt, stars(p), " [",
                                        sprintf("%.2f", conf_low), ", ",
                                        sprintf("%.2f", conf_high), "]"))
  )

cat("\n===== PAIRWISE CORRELATIONS (r, p, n) — FULL =====\n")
print(cor_table_full %>%
        mutate(r = round(r, 3),
               p = signif(p, 3),
               conf_low = round(conf_low, 3),
               conf_high = round(conf_high, 3)),
      n = Inf, width = Inf)

cat("\n===== FORMATTED (r + stars + 95% CI) — FULL =====\n")
print(cor_table_fmt %>% select(var1, var2, r_ci), n = Inf, width = Inf)













# ===== Stepwise Regression: DM (AV) ~ EFs (Predictors) =====

# 1) z-standardized
z <- function(x) as.numeric(scale(x))

df_z <- df_person %>%
  mutate(
    # EFs
    z_flankereffect       = z(flankereffect),
    z_nl_switchcost       = z(nl_switchcost),
    z_corsi_product_score = z(corsi_product_score),
    # DMs
    z_quality_first_option = z(quality_first_option),
    z_quality_all_options  = z(quality_all_options),
    z_quality_decision     = z(quality_decision),
    z_num_options          = z(num_options),
    z_ttf_freq             = z(ttf_freq)
  )

efs_z <- c("z_flankereffect","z_nl_switchcost","z_corsi_product_score")
DMs_z <- c("z_quality_first_option","z_quality_all_options",
           "z_quality_decision","z_num_options","z_ttf_freq")

# Kontrollen
controls <- character(0)

# ___________ #
vif_manual <- function(data, preds){
  out <- numeric(length(preds)); names(out) <- preds
  for (p in preds) {
    others <- setdiff(preds, p)
    if (!length(others)) { out[p] <- NA_real_; next }
    fit <- lm(as.formula(paste(p, "~", paste(others, collapse = " + "))), data = data)
    R2  <- summary(fit)$r.squared
    out[p] <- ifelse(is.finite(R2) && R2 < 1, 1/(1 - R2), NA_real_)
  }
  out
}

tidy_lm <- function(fit){
  sm <- summary(fit)
  df2 <- sm$df[2]
  tcrit <- if (is.finite(df2) && df2 > 0) qt(0.975, df = df2) else NA_real_
  coefs <- tibble::as_tibble(coef(sm), rownames = "term") %>%
    dplyr::rename(estimate = `Estimate`, std.error = `Std. Error`,
                  statistic = `t value`, p.value = `Pr(>|t|)`) %>%
    dplyr::mutate(
      conf.low  = if (is.finite(tcrit)) estimate - tcrit*std.error else NA_real_,
      conf.high = if (is.finite(tcrit)) estimate + tcrit*std.error else NA_real_
    ) %>%
    dplyr::mutate(dplyr::across(c(estimate, conf.low, conf.high, p.value), ~ signif(.x, 4))) %>%
    dplyr::arrange(dplyr::desc(abs(estimate)))
  p_overall <- if (!is.null(sm$fstatistic)) {
    signif(pf(sm$fstatistic[1], sm$fstatistic[2], sm$fstatistic[3], lower.tail = FALSE), 3)
  } else NA_real_
  list(
    summary = tibble::tibble(
      r_squared     = round(sm$r.squared, 3),
      adj_r_squared = round(sm$adj.r.squared, 3),
      AIC = round(AIC(fit), 2),
      BIC = round(BIC(fit), 2),
      p_overall = p_overall
    ),
    coefficients = coefs
  )
}
is_intercept_only <- function(fit) length(coef(fit)) == 1

# robust Fitter: 
fit_models_dm_from_efs <- function(response, preds, data, controls = character(0),
                                   do_stepwise = TRUE, direction = "both"){
  vars <- c(response, preds, controls)
  d <- data %>% dplyr::select(dplyr::all_of(vars)) %>% tidyr::drop_na()
  if (nrow(d) < 3) stop(paste0("Zu wenig Complete-Cases für ", response, "."))
  preds_ok <- preds[sapply(d[preds], function(v) sd(v) > 0 & sum(!is.na(v)) >= 3)]
  if (!length(preds_ok)) stop("Keine gültigen Prädiktoren mit Varianz > 0.")
  rhs <- paste(c(preds_ok, controls), collapse = " + ")
  form_full <- as.formula(paste(response, "~", rhs))
  fit_full  <- lm(form_full, data = d, na.action = na.fail)
  if (do_stepwise) {
    fit_step <- try(stats::step(fit_full, direction = direction, trace = 0), silent = TRUE)
    if (inherits(fit_step, "try-error")) fit_step <- stats::step(fit_full, direction = "backward", trace = 0)
  } else fit_step <- fit_full
  list(full = fit_full, step = fit_step, preds_used = preds_ok, controls = controls, n_used = nrow(d))
}

# 3) Models (DM ~ EFs)
models_dm_from_efs <- lapply(DMs_z, function(dv)
  fit_models_dm_from_efs(dv, efs_z, df_z, controls = controls, do_stepwise = TRUE))
names(models_dm_from_efs) <- DMs_z

# 4) Output
apa_line <- function(fit_step, dv_label){
  gl <- broom::glance(fit_step)
  if (is_intercept_only(fit_step)) {
    return(paste0(dv_label, ": stepwise behielt keine EF-Prädiktoren (Intercept-only)."))
  }
  co <- broom::tidy(fit_step, conf.int = TRUE) %>%
    filter(term != "(Intercept)") %>%
    mutate(across(c(estimate, conf.low, conf.high, p.value), ~ signif(.x, 3)))
  betas <- paste0(co$term, " (β = ", co$estimate, ", 95% CI [",
                  co$conf.low, ", ", co$conf.high, "], p = ", co$p.value, ")",
                  collapse = "; ")
  paste0(
    dv_label, ": R² = ", round(gl$r.squared, 3),
    ", adj. R² = ", round(gl$adj.r.squared, 3),
    ", p_overall = ", ifelse(is.na(gl$p.value), "NA", signif(gl$p.value, 3)),
    ". Retained: ", betas
  )
}

for (dv in names(models_dm_from_efs)) {
  cat("\n==============================\nDM (AV): ", dv, " ~ EFs (z)\n==============================\n", sep = "")
  mod <- models_dm_from_efs[[dv]]
  cat("N =", mod$n_used,
      if (length(mod$controls)) paste0("; Controls: ", paste(mod$controls, collapse=", ")) else "", "\n")
  
  cat("\n-- Full model --\n")
  out_full <- tidy_lm(mod$full); print(out_full$summary)
  cat("\nStandardized Betas (Full model):\n"); print(out_full$coefficients)
  
  cat("\nPredictor-Correlation (EFs):\n")
  print(round(cor(dplyr::select(model.frame(mod$full), dplyr::all_of(mod$preds_used)),
                  use = "pairwise.complete.obs"), 3))
  cat("\nVIF (Full model):\n")
  print(round(vif_manual(model.frame(mod$full), mod$preds_used), 3))
  
  cat("\n-- Stepwise-Model --\n")
  if (is_intercept_only(mod$step)) {
    cat("[Stepwise] no EF predictors retained (Intercept-only).\n")
  } else {
    out_step <- tidy_lm(mod$step); print(out_step$summary)
    cat("\nStandardized Betas (Stepwise):\n"); print(out_step$coefficients)
  }
  
  cat("\nAPA:\n", apa_line(mod$step, dv), "\n", sep = "")
}

