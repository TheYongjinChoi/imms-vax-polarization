# ==============================================================
# 02_imputation.R
# Output  : df.vci.impute (df_vci_impute.dta),
#           df.mmr.impute (df_mmr_impute.dta)
# ==============================================================


# ── Helper: run country-specific MICE ─────────────────────────

run_mice <- function(df_country, vars, varsOrd, varsBin, varsMulti,
                     varsCont, varsVax = NULL) {

  # Drop variables absent or all-NA in this country
  vars_cc <- vars[vars %in% names(df_country)]
  vars_cc <- vars_cc[colSums(!is.na(df_country[vars_cc])) > 0]
  if (length(vars_cc) == 0) return(df_country)

  # Imputation dataset
  df_imp <- df_country |>
    dplyr::select(all_of(vars_cc)) |>
    sjlabelled::remove_all_labels() |>
    mutate(
      across(intersect(varsOrd,   vars_cc), ~ ordered(.x)),
      across(intersect(varsBin,   vars_cc), ~ factor(.x)),
      across(intersect(varsMulti, vars_cc), ~ factor(.x))
    ) |>
    as.data.frame()

  # Non-imputed variables (kept aside)
  df_rest <- df_country |> dplyr::select(-all_of(vars))

  # Imputation methods
  meth <- mice::make.method(df_imp)
  meth[] <- ""
  meth[intersect(varsOrd,   vars_cc)] <- "polr"
  meth[intersect(varsBin,   vars_cc)] <- "logreg"
  meth[intersect(varsMulti, vars_cc)] <- "polyreg"
  meth[intersect(varsCont,  vars_cc)] <- "pmm"

  # Predictor matrix
  pred <- mice::make.predictorMatrix(df_imp)
  diag(pred) <- 0

  # Vaccination variables: used as predictors only, never imputed
  if (!is.null(varsVax)) {
    vax_cc <- intersect(varsVax, names(df_imp))
    if (length(vax_cc) > 0) {
      pred[vax_cc, ]      <- 0
      pred[, vax_cc]      <- 1
      pred[vax_cc, vax_cc] <- 0
    }
  }

  # Run MICE
  imp <- mice::mice(df_imp, m = 10, maxit = 30, seed = 123,
                    method = meth, predictorMatrix = pred,
                    printFlag = FALSE)

  # Combine imputed + non-imputed columns
  df_out <- dplyr::bind_cols(mice::complete(imp), df_rest)
  rownames(df_out) <- NULL
  df_out
}


# ── Helper: collapse imputed list to data frame ────────────────

combine_imp <- function(imp_list) {
  lapply(imp_list, function(df) {
    df |>
      mutate(
        across(where(is.ordered), ~ as.numeric(as.character(.x))),
        across(where(is.factor),  ~ as.character(.x))
      )
  }) |> dplyr::bind_rows()
}


# ── Helper: recode 6-point political scales to 3-category ─────

recode_po3 <- function(df) {
  df |> mutate(
    poRight3 = case_when(
      poRight6 %in% 1:2 ~ 0,
      poRight6 %in% 3:4 ~ 1,
      poRight6 %in% 5:6 ~ 2,
      TRUE ~ NA_real_
    ),
    poAuth3 = case_when(
      poAuth6 %in% 1:2 ~ 0,
      poAuth6 %in% 3:4 ~ 1,
      poAuth6 %in% 5:6 ~ 2,
      TRUE ~ NA_real_
    )
  )
}


# ── 1. VCI imputation ─────────────────────────────────────────

varsOrd_vci   <- c("vcImp_re", "vcChd_re", "vcSaf_re", "vcEff_re",
                   "poRight6", "poAuth6")
varsBin_vci   <- c("female", "edu", "income", "job")
varsMulti_vci <- c("rural")
varsCont_vci  <- c("age")
vars_vci      <- c(varsOrd_vci, varsBin_vci, varsMulti_vci, varsCont_vci)

countries_vci <- intersect(clist1, unique(df.imms$ctryTxt))
imp_list_vci  <- list()

for (cc in countries_vci) {
  cat("VCI imputation:", cc, "\n")
  imp_list_vci[[cc]] <- run_mice(
    df_country = dplyr::filter(df.imms, ctryTxt == cc),
    vars       = vars_vci,
    varsOrd    = varsOrd_vci,
    varsBin    = varsBin_vci,
    varsMulti  = varsMulti_vci,
    varsCont   = varsCont_vci,
    varsVax    = "vxMMR"
  )
}

df.vci.impute <- combine_imp(imp_list_vci) |>
  mutate(
    vci = rowMeans(across(c(vcImp_re, vcChd_re, vcSaf_re, vcEff_re)),
                   na.rm = TRUE),
    across(c(female, age, edu, job, income, rural), as.numeric)
  ) |>
  recode_po3()

write_dta(df.vci.impute, "df_vci_impute.dta")


# ── 2. MMR imputation (MMR-eligible children only) ────────────

varsOrd_mmr   <- c("poRight6", "poAuth6")
varsBin_mmr   <- c("vxMMR", "female", "edu", "income", "job")
varsMulti_mmr <- c("rural")
varsCont_mmr  <- c("age")
vars_mmr      <- c(varsOrd_mmr, varsBin_mmr, varsMulti_mmr, varsCont_mmr)

df.imms.mmr   <- dplyr::filter(df.imms, req_MMR == 1)
countries_mmr <- intersect(clist1, unique(df.imms.mmr$ctryTxt))
imp_list_mmr  <- list()

for (cc in countries_mmr) {
  cat("MMR imputation:", cc, "\n")
  imp_list_mmr[[cc]] <- run_mice(
    df_country = dplyr::filter(df.imms.mmr, ctryTxt == cc),
    vars       = vars_mmr,
    varsOrd    = varsOrd_mmr,
    varsBin    = varsBin_mmr,
    varsMulti  = varsMulti_mmr,
    varsCont   = varsCont_mmr,
    varsVax    = "vxMMR"
  )
}

df.mmr.impute <- combine_imp(imp_list_mmr) |>
  mutate(across(c(vxMMR, female, age, edu, job, income, rural), as.numeric)) |>
  recode_po3()

write_dta(df.mmr.impute, "df_mmr_impute.dta")