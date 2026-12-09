################################################################################
# COPS: rebuild the final cohort files with the maternal diabetes fix
#
# Why:
#   Researchers reported implausible maternal diabetes figures in the COPS
#   fetus and pregnancy files (~68% pre-existing diabetes). Cause: a recode
#   added in commit 88d41a2 (30 Aug 2022) to "1k. read in qcovid.r":
#       q_diag_diabetes_x = case_when(is.na(x) ~ 0, T ~ 1)
#   The March 2020 QCOVID file stores "no" as 0 (not NA), so every March 2020
#   row became 1. Script 5c attaches the March 2020 file to pregnancies that
#   started before 2021-01-01, so nearly all of those mothers were classed as
#   "pre-existing_diabetes" in x_diabetes (6a) and diabetes (6b).
#   Fixed in "1k. read in qcovid.r" (November 2026): replace_na(x, 0).
#
# Which run:
#   The released files come from the pipeline run of Aug-Sep 2022 (final files
#   written 4 Oct 2022), kept in an archive folder on the PHS network.
#
# Why the pipeline is not re-run from 1k:
#   - 1k and 5c read source extracts that are no longer accessible.
#   - 6a reads a SIMD postcode lookup version that no longer exists.
#
# Method:
#   1. Take the archived output of 6aa (script6_baby_level_record_infection.rds),
#      which is the input to 6b and 9.
#   2. Correct q_diag_diabetes_1/_2 for rows linked to the March 2020 QCOVID
#      file, using the raw March 2020 file (missing -> 0, as the fixed 1k does).
#      1k, 5c, 6a and 6aa pass these two columns through unchanged, so this
#      gives the values a full re-run would.
#   3. Recompute the two 6a columns derived from them (q_covid_diag_any and
#      x_diabetes) with code copied from "6a determine authoritative values.r"
#      (lines 501-532 and 567-575). First check that this code reproduces the
#      released values exactly from the unpatched file.
#   4. Run the unchanged pipeline scripts 6b and 9.
#   5. Compare the new final files with the released ones, column by column.
#      Only the diabetes-related columns should differ.
#   The corrected script6_baby_level_record_infection.rds and
#   script6b_pregnancy_level_record.rds in work_dir replaced the files
#   provided to researchers through eDRIS (November 2026).
#
# Run:
#   As with the rest of the COPS code, server paths have been removed. Set the
#   folder paths in section 0 (and folder_data etc. as for the main pipeline)
#   before running. Restart R first, then source this whole file.
#   Writes only to work_dir. The archived run is only read.
################################################################################


#### 0. Settings ###############################################################

archive_run <- "path/to/archived 2022 run/"   # set before running
work_dir    <- "path/to/diabetes_fix_rerun/"  # set before running
audit_dir   <- paste0(work_dir, "audit/")

released_6aa   <- paste0(archive_run, "final_file/script6_baby_level_record_infection.rds")
released_fetus <- paste0(archive_run, "source_data/fetus_level_record_final_file.rds")
released_preg  <- paste0(archive_run, "source_data/pregnancy_level_record_final_file.rds")


#### 1. Setup (0b. setup.r without the SMRA login) #############################
# None of the scripts run here query SMRA, so the connection (lines 59-62 of
# 0b. setup.r) is skipped. 0b. setup.r itself is not modified.

path_to_scripts <- file.path(here::here(), "COPS code/")

setup_code <- readLines(paste0(path_to_scripts, "0b. setup.r"))
stopifnot(grepl("^SMRAConnection <- dbConnect", setup_code[59]),
          grepl("pass.txt", setup_code[62]))
eval(parse(text = setup_code[-(59:62)]))

# 6b and 9 read and write via folder_temp_data
folder_temp_data <- work_dir

dir.create(audit_dir, recursive = TRUE, showWarnings = FALSE)
writeLines(c(paste("Run started:", Sys.time()),
             paste("User:", Sys.info()[["user"]]),
             paste("Git commit:", system(paste("git -C", shQuote(here::here()), "rev-parse HEAD"), intern = TRUE)),
             paste("Git branch:", system(paste("git -C", shQuote(here::here()), "rev-parse --abbrev-ref HEAD"), intern = TRUE)),
             "", capture.output(sessionInfo())),
           paste0(audit_dir, "00_run_info.txt"))


#### 2. Helper functions #######################################################

# Number of rows that differ, per column. Compared as text; NA == NA is "same".
compare_files <- function(old, new, label, expected) {
  common <- intersect(names(old), names(new))
  n_diff <- vapply(common, function(col) {
    a <- as.character(old[[col]]); b <- as.character(new[[col]])
    same <- ifelse(is.na(a) | is.na(b), is.na(a) & is.na(b), a == b)
    sum(!same)
  }, integer(1))
  tibble(file = label, column = common, n_diff = n_diff,
         expected_to_change = common %in% expected) %>%
    bind_rows(tibble(file = label, column = setdiff(names(old), names(new)), n_diff = NA_integer_,
                     expected_to_change = FALSE, note = "only in released file"),
              tibble(file = label, column = setdiff(names(new), names(old)), n_diff = NA_integer_,
                     expected_to_change = FALSE, note = "only in new file"))
}

same_values <- function(a, b) {
  a <- as.character(a); b <- as.character(b)
  all(ifelse(is.na(a) | is.na(b), is.na(a) & is.na(b), a == b))
}

split_table <- function(df, col, label, version) {
  df %>% ungroup() %>% count(category = .data[[col]]) %>%
    mutate(pct = round(100 * n / sum(n), 1), file = label, version = version)
}

# q_covid_diag_any and x_diabetes, exactly as derived in
# "6a determine authoritative values.r" (lines 501-532 and 567-575).
derive_6a_diabetes_cols <- function(df) {
  df %>%
    ungroup() %>%
    select(q_diag_af, q_diag_asthma, q_diag_blood_cancer, q_diag_ccf, q_diag_cerebralpalsy,
           q_diag_chd, q_diag_cirrhosis, q_diag_renal_failure, q_diag_congen_hd, q_diag_copd,
           q_diag_dementia, q_diag_diabetes_1, q_diag_diabetes_2, q_diag_epilepsy, q_diag_fracture,
           q_diag_neuro, q_diag_parkinsons, q_diag_pulm_hyper, q_diag_pulm_rare, q_diag_pvd,
           q_diag_ra_sle, q_diag_resp_cancer, q_diag_sev_ment_ill, q_diag_sickle_cell,
           q_diag_stroke, q_diag_vte, smr02_diabetes) %>%
    rowwise() %>%
    mutate(q_covid_diag_any = max_(c( q_diag_af,
                                      q_diag_asthma,
                                      q_diag_blood_cancer,
                                      q_diag_ccf,
                                      q_diag_cerebralpalsy,
                                      q_diag_chd,
                                      q_diag_cirrhosis,
                                      q_diag_renal_failure,
                                      q_diag_congen_hd,
                                      q_diag_copd,
                                      q_diag_dementia,
                                      q_diag_diabetes_1,
                                      q_diag_diabetes_2,
                                      q_diag_epilepsy,
                                      q_diag_fracture,
                                      q_diag_neuro,
                                      q_diag_parkinsons,
                                      q_diag_pulm_hyper,
                                      q_diag_pulm_rare,
                                      q_diag_pvd,
                                      q_diag_ra_sle,
                                      q_diag_resp_cancer,
                                      q_diag_sev_ment_ill,
                                      q_diag_sickle_cell,
                                      q_diag_stroke,
                                      q_diag_vte))) %>%
    ungroup() %>%
    mutate(x_diabetes = case_when(smr02_diabetes == 2 ~ "gestational_diabetes",
                                  smr02_diabetes == 1 | (q_diag_diabetes_1 == 1 | q_diag_diabetes_2 == 1) ~ "pre-existing_diabetes",
                                  smr02_diabetes == 3 & q_diag_diabetes_1 == 0 & q_diag_diabetes_2 == 0 ~ "diabetes_onset_unknown",
                                  smr02_diabetes %in% c(4, 9) ~ "confirmed_no_diabetes",
                                  q_diag_diabetes_1 == 0 & q_diag_diabetes_2 == 0 ~ "assumed_no_diabetes",
                                  T ~ "unknown")) %>%
    select(q_covid_diag_any, x_diabetes)
}


#### 3. Load the archived 6aa output and the raw March 2020 QCOVID flags ######

fetus_old <- readRDS(released_6aa)
stopifnot(all(c("qversion", "mother_eave_linkno", "q_diag_diabetes_1", "q_diag_diabetes_2",
                "q_covid_diag_any", "x_diabetes", "smr02_diabetes") %in% names(fetus_old)))

raw_march <- readRDS(paste0(folder_data, "network_folder/qcovid_march_2020.rds")) %>%
  ungroup() %>%
  transmute(.key = as.character(EAVE_LINKNO),
            .d1  = as.numeric(Q_DIAG_DIABETES_1),
            .d2  = as.numeric(Q_DIAG_DIABETES_2))
stopifnot(!anyDuplicated(raw_march$.key),
          all(raw_march$.d1 %in% c(0, 1)),
          all(raw_march$.d2 %in% c(0, 1)))


#### 4. Check the copied 6a code reproduces the released values ##############

repro <- derive_6a_diabetes_cols(fetus_old)
stopifnot(same_values(repro$q_covid_diag_any, fetus_old$q_covid_diag_any),
          same_values(repro$x_diabetes,       fetus_old$x_diabetes))
rm(repro)
message("Step 4 done: copied 6a code reproduces released q_covid_diag_any and x_diabetes exactly")


#### 5. Correct the flags and recompute the derived columns ###################
# Base R indexing, so row order and all other columns stay exactly as they were.

fetus_new <- fetus_old

idx      <- match(as.character(fetus_new$mother_eave_linkno), raw_march$.key)
is_march <- fetus_new$qversion %in% "March2020"
d1 <- raw_march$.d1[idx]; d1[is.na(d1)] <- 0
d2 <- raw_march$.d2[idx]; d2[is.na(d2)] <- 0
fetus_new$q_diag_diabetes_1[is_march] <- d1[is_march]
fetus_new$q_diag_diabetes_2[is_march] <- d2[is_march]

derived <- derive_6a_diabetes_cols(fetus_new)
fetus_new$q_covid_diag_any <- derived$q_covid_diag_any
fetus_new$x_diabetes       <- derived$x_diabetes
rm(derived, idx, d1, d2)

# Only these four columns may differ from the archived file
fetus_expected <- c("q_diag_diabetes_1", "q_diag_diabetes_2", "q_covid_diag_any", "x_diabetes")
patch_cmp <- compare_files(fetus_old, fetus_new, "script6_baby_level_record_infection", fetus_expected)
stopifnot(nrow(fetus_old) == nrow(fetus_new),
          identical(names(fetus_old), names(fetus_new)),
          all(patch_cmp$n_diff[!patch_cmp$expected_to_change] == 0))

patch_counts <- bind_rows(
  fetus_old %>% ungroup() %>% count(qversion, q_diag_diabetes_1, q_diag_diabetes_2) %>% mutate(version = "before"),
  fetus_new %>% ungroup() %>% count(qversion, q_diag_diabetes_1, q_diag_diabetes_2) %>% mutate(version = "after"))
write_csv(patch_counts, paste0(audit_dir, "01_patch_counts_fetus.csv"))
write_csv(patch_cmp,    paste0(audit_dir, "01_patch_columns_changed_6aa.csv"))
print(patch_counts, n = Inf)

write_rds(fetus_new, paste0(work_dir, "script6_baby_level_record_infection.rds"), compress = "gz")
rm(fetus_old, fetus_new)
message("Step 5 done: corrected 6aa output written to ", work_dir)


#### 6. Run the unchanged pipeline scripts 6b and 9 ###########################
# Note: 9 uses mutate_if(..., funs(as.logical(.))). If the installed dplyr no
# longer supports funs(), this step stops with an error and 9 needs a small
# compatibility edit (funs(as.logical(.)) -> as.logical), with no change in result.

for (s in c("6b create pregnancy level file.R",
            "9 final file updates.R")) {
  message("Running ", s, " (started ", format(Sys.time(), "%H:%M"), ")")
  source(paste0(path_to_scripts, s))
}
message("Step 6 done: final files written to ", work_dir)


#### 7. Compare new final files with the released ones ########################

# Pregnancy level
preg_old <- readRDS(released_preg)
preg_new <- readRDS(paste0(work_dir, "pregnancy_level_record_final_file.rds"))
stopifnot(nrow(preg_old) == nrow(preg_new))
preg_cmp <- compare_files(preg_old, preg_new, "pregnancy",
                          c("q_diag_diabetes_1", "q_diag_diabetes_2", "diabetes"))
preg_split <- bind_rows(split_table(preg_old, "diabetes", "pregnancy", "released"),
                        split_table(preg_new, "diabetes", "pregnancy", "fixed"))
rm(preg_old, preg_new)

# Fetus level
fetus_old <- readRDS(released_fetus)
fetus_new <- readRDS(paste0(work_dir, "fetus_level_record_final_file.rds"))
stopifnot(nrow(fetus_old) == nrow(fetus_new))
fetus_cmp <- compare_files(fetus_old, fetus_new, "fetus", fetus_expected)
fetus_split <- bind_rows(split_table(fetus_old, "x_diabetes", "fetus", "released"),
                         split_table(fetus_new, "x_diabetes", "fetus", "fixed"))
rm(fetus_old, fetus_new)

comparison <- bind_rows(preg_cmp, fetus_cmp)
splits     <- bind_rows(preg_split, fetus_split)
write_csv(comparison, paste0(audit_dir, "02_column_comparison.csv"))
write_csv(splits,     paste0(audit_dir, "03_diabetes_split_before_after.csv"))

unexpected <- comparison %>% filter((n_diff > 0 & !expected_to_change) | is.na(n_diff))

cat("\n==== Columns that changed ====\n");  print(comparison %>% filter(n_diff > 0), n = Inf)
cat("\n==== Unexpected differences (should be empty) ====\n"); print(unexpected, n = Inf)
cat("\n==== Diabetes split, released vs fixed ====\n"); print(splits, n = Inf)



writeLines(c(paste("Run finished:", Sys.time()),
             paste("Unexpected differences vs released final files:", nrow(unexpected))),
           paste0(audit_dir, "04_run_finished.txt"))
message("Done. Audit outputs in ", audit_dir)
