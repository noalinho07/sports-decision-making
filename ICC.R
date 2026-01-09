## ===== Pakete =====
need <- c("tidyverse","readxl","janitor","psych","irr","glue")
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) install.packages(to_install)
invisible(lapply(need, library, character.only = TRUE))
install.packages("lpSolve")
library(irr)

## ===== DATA =====
file_vb <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/coaches_ratings_volleyball.xlsx"
file_eh <- "/Users/noahjensen/Google Drive/MASTERARBEIT/Excel_for_R/coaches_ratings_eishockey.xlsx"
stopifnot(file.exists(file_vb), file.exists(file_eh))

## ===== ICC aus breitem Datensatz =====
compute_icc_from_wide <- function(dat, id_cols = c("video","option"), rater_prefix = "trainer") {
  dat <- dat %>% janitor::clean_names()
  # Ratersäulen identifizieren
  rater_cols <- dat %>% select(starts_with(rater_prefix)) %>% colnames()
  if (length(rater_cols) < 2) stop("Nicht genug Rater-Spalten gefunden.")
  
  # Alles in numeric, NAs zulassen
  dat[rater_cols] <- lapply(dat[rater_cols], function(x) suppressWarnings(as.numeric(x)))
  
  # Zeilen mit fehlenden Raterwerten entfernen, damit ICC stabil ist
  ratings_mat <- dat %>% select(all_of(rater_cols)) %>% drop_na() %>% as.matrix()
  
  # ICC
  icc_single <- irr::icc(ratings_mat, model = "twoway", type = "agreement", unit = "single")
  icc_average <- irr::icc(ratings_mat, model = "twoway", type = "agreement", unit = "average")
  
  # Auch psych::ICC
  psych_icc <- psych::ICC(ratings_mat)
  
  # Cronbachs Alpha
  alpha_out <- psych::alpha(ratings_mat)
  
  list(
    rater_cols   = rater_cols,
    n_items      = nrow(ratings_mat),
    icc_single   = icc_single,
    icc_average  = icc_average,
    psych_icc    = psych_icc,
    alpha        = alpha_out
  )
}

## ===== Einlesen =====
ratings_vb <- readxl::read_excel(file_vb) %>% janitor::clean_names()
ratings_eh <- readxl::read_excel(file_eh) %>% janitor::clean_names()

## ===== Gesamt-ICC pro Sport =====
res_vb <- compute_icc_from_wide(ratings_vb, rater_prefix = "trainer")
res_eh <- compute_icc_from_wide(ratings_eh, rater_prefix = "trainer")

## ===== Ausgabe Volleyball =====
cat(glue("\nVOLLEYBALL — {length(res_vb$rater_cols)} Rater, {res_vb$n_items} Optionen/Items\n"))
print(res_vb$icc_single)   # ICC(2,1) – Einzelrater
print(res_vb$icc_average)  # ICC(2,k) – gemittelter Score
cat("\npsych::ICC Übersicht (u. a. ICC2/ICC3):\n"); print(res_vb$psych_icc$results)
cat("\nCronbach's α:\n"); print(res_vb$alpha$total)

## ===== Ausgabe Eishockey =====
cat(glue("\nEISHOCKEY — {length(res_eh$rater_cols)} Rater, {res_eh$n_items} Optionen/Items\n"))
print(res_eh$icc_single)   # ICC(2,1)
print(res_eh$icc_average)  # ICC(2,k)
cat("\npsych::ICC Übersicht (u. a. ICC2/ICC3):\n"); print(res_eh$psych_icc$results)
cat("\nCronbach's α:\n"); print(res_eh$alpha$total)

## ===== ICC pro Video =====
compute_icc_by_group <- function(dat, group_var = "video", rater_prefix = "trainer", min_n = 3) {
  dat <- dat %>% janitor::clean_names()
  if (!group_var %in% names(dat)) {
    message(glue("Hinweis: '{group_var}' nicht gefunden – überspringe gruppenweise ICC."))
    return(NULL)
  }
  rater_cols <- dat %>% select(starts_with(rater_prefix)) %>% colnames()
  dat[rater_cols] <- lapply(dat[rater_cols], function(x) suppressWarnings(as.numeric(x)))
  
  dat %>%
    group_by(.data[[group_var]]) %>%
    group_modify(~{
      m <- .x %>% select(all_of(rater_cols)) %>% drop_na()
      if (nrow(m) < min_n) return(tibble(icc2k = NA_real_, icc2_1 = NA_real_, n = nrow(m)))
      m <- as.matrix(m)
      out_avg <- irr::icc(m, model = "twoway", type = "agreement", unit = "average")
      out_single <- irr::icc(m, model = "twoway", type = "agreement", unit = "single")
      tibble(
        icc2k = unname(out_avg$value),
        icc2_1 = unname(out_single$value),
        n = nrow(m)
      )
    }) %>%
    ungroup() %>%
    rename(!!group_var := 1)
}

icc_by_video_vb <- compute_icc_by_group(ratings_vb, group_var = "video", rater_prefix = "trainer")
icc_by_video_eh <- compute_icc_by_group(ratings_eh, group_var = "video", rater_prefix = "trainer")

if (!is.null(icc_by_video_vb)) { cat("\nICC pro Video — Volleyball:\n"); print(icc_by_video_vb) }
if (!is.null(icc_by_video_eh)) { cat("\nICC pro Video — Eishockey:\n"); print(icc_by_video_eh) }

