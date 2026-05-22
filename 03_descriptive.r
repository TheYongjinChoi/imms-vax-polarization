# ==============================================================
# 03_descriptive.R
# Input   : df_vci_impute.dta, df_mmr_impute.dta
# Output  : Table1_unweighted.docx, Table1_weighted.docx
# ==============================================================

df.vci.impute <- read_stata("df_vci_impute.dta")
df.mmr.impute <- read_stata("df_mmr_impute.dta")

# Column order for final tables
ctry_order <- c(
  "All countries",
  "TCD", "COD", "GHA", "KEN", "NGA", "SEN", "SSD", "ZAF",
  "FRA", "NLD", "ROU", "TUR", "GBR",
  "IDN", "JPN", "PHL", "KOR",
  "BRA", "CAN", "MEX", "USA"
)

rename_map <- c(
  Country          = "ctryAbb",
  Observations     = "Obs",
  VCI              = "vci",
  VCI_Progressive  = "vci_left",
  `VCI_Mod (P-C)`  = "vci_ind1",
  VCI_Conservative = "vci_right",
  VCI_Libertarian  = "vci_lib",
  `VCI_Mod (L-A)`  = "vci_ind2",
  VCI_Authoritarian = "vci_auth",
  `MMR eligibility` = "req_MMR",
  MMR_Vaccinated   = "mmr",
  MMR_Progressive  = "mmr_left",
  `MMR_Mod (P-C)`  = "mmr_ind1",
  MMR_Conservative = "mmr_right",
  MMR_Libertarian  = "mmr_lib",
  `MMR_Mod (L-A)`  = "mmr_ind2",
  MMR_Authoritarian = "mmr_auth",
  Progressive      = "poRight_0",
  `Moderate (P-C)` = "poRight_1",
  Conservative     = "poRight_2",
  Libertarian      = "poAuth_0",
  `Moderate (L-A)` = "poAuth_1",
  Authoritarian    = "poAuth_2",
  Female           = "female",
  Urban            = "rural_0",
  `Peri-urban`     = "rural_1",
  Rural            = "rural_2",
  `18-34`          = "age_18_34",
  `35-44`          = "age_35_44",
  `45+`            = "age_45",
  `Tertiary+`      = "edu",
  `Basic goods+`   = "income",
  Employed         = "unemployed"
)


# ── Helper: summarise one group ───────────────────────────────

summarise_desc <- function(data1, data2 = data1, w = NULL) {

  wm <- function(x, wt) {
    if (is.null(wt)) round(mean(x, na.rm = TRUE), 2)
    else             round(weighted.mean(x, wt, na.rm = TRUE), 2)
  }
  wm_pct <- function(x, wt) {
    if (is.null(wt)) round(mean(x, na.rm = TRUE) * 100, 2)
    else             round(weighted.mean(x, wt, na.rm = TRUE) * 100, 2)
  }

  wt1 <- if (!is.null(w)) data1[[w]] else NULL
  wt2 <- if (!is.null(w)) data2[[w]] else NULL

  tmp1 <- data1 |>
    mutate(
      vci_left  = ifelse(poRight3 == 0, vci, NA),
      vci_ind1  = ifelse(poRight3 == 1, vci, NA),
      vci_right = ifelse(poRight3 == 2, vci, NA),
      vci_lib   = ifelse(poAuth3  == 0, vci, NA),
      vci_ind2  = ifelse(poAuth3  == 1, vci, NA),
      vci_auth  = ifelse(poAuth3  == 2, vci, NA)
    ) |>
    summarise(
      Obs       = n(),
      vci       = wm(vci,       wt1),
      vci_left  = wm(vci_left,  wt1),
      vci_ind1  = wm(vci_ind1,  wt1),
      vci_right = wm(vci_right, wt1),
      vci_lib   = wm(vci_lib,   wt1),
      vci_ind2  = wm(vci_ind2,  wt1),
      vci_auth  = wm(vci_auth,  wt1),
      req_MMR   = wm_pct(req_MMR,     wt1),
      poRight_0 = wm_pct(poRight3 == 0, wt1),
      poRight_1 = wm_pct(poRight3 == 1, wt1),
      poRight_2 = wm_pct(poRight3 == 2, wt1),
      poAuth_0  = wm_pct(poAuth3  == 0, wt1),
      poAuth_1  = wm_pct(poAuth3  == 1, wt1),
      poAuth_2  = wm_pct(poAuth3  == 2, wt1),
      female    = wm_pct(female,        wt1),
      edu       = wm_pct(edu == 1,      wt1),
      income    = wm_pct(income == 1,   wt1),
      unemployed = wm_pct(job == 1,     wt1),
      age_18_34 = wm_pct(age == 0,      wt1),
      age_35_44 = wm_pct(age == 1,      wt1),
      age_45    = wm_pct(age == 2,      wt1),
      rural_0   = wm_pct(rural == 0,    wt1),
      rural_1   = wm_pct(rural == 1,    wt1),
      rural_2   = wm_pct(rural == 2,    wt1)
    )

  tmp2 <- data2 |>
    filter(req_MMR == 1) |>
    mutate(
      mmr_left  = ifelse(poRight3 == 0, vxMMR, NA),
      mmr_ind1  = ifelse(poRight3 == 1, vxMMR, NA),
      mmr_right = ifelse(poRight3 == 2, vxMMR, NA),
      mmr_lib   = ifelse(poAuth3  == 0, vxMMR, NA),
      mmr_ind2  = ifelse(poAuth3  == 1, vxMMR, NA),
      mmr_auth  = ifelse(poAuth3  == 2, vxMMR, NA)
    ) |>
    summarise(
      mmr       = wm_pct(vxMMR,    wt2),
      mmr_left  = wm_pct(mmr_left,  wt2),
      mmr_ind1  = wm_pct(mmr_ind1,  wt2),
      mmr_right = wm_pct(mmr_right, wt2),
      mmr_lib   = wm_pct(mmr_lib,   wt2),
      mmr_ind2  = wm_pct(mmr_ind2,  wt2),
      mmr_auth  = wm_pct(mmr_auth,  wt2)
    )

  bind_cols(tmp1, tmp2)
}


# ── Helper: transpose wide table to variable × country format ─

transpose_tbl <- function(x, rowname_col = "Variable") {
  x_df       <- as.data.frame(x)
  rn         <- x_df[[1]]
  x_df[[1]]  <- NULL
  rownames(x_df) <- rn
  out <- as.data.frame(t(x_df), stringsAsFactors = FALSE) |>
    rownames_to_column(var = rowname_col)
  out[] <- lapply(out, function(v) {
    suppressWarnings(v_num <- as.numeric(v))
    if (all(is.na(v_num))) v else v_num
  })
  as_tibble(out)
}


# ── Build unweighted tables ────────────────────────────────────

desc_unweighted <- bind_rows(
  df.vci.impute |>
    summarise_desc(data2 = df.mmr.impute) |>
    mutate(ctryAbb = "All countries") |>
    select(ctryAbb, everything()),
  df.vci.impute |>
    group_by(ctryAbb) |>
    group_modify(~ summarise_desc(.x, data2 = df.mmr.impute)) |>
    ungroup()
)


# ── Build weighted tables ──────────────────────────────────────

desc_weighted <- bind_rows(
  df.vci.impute |>
    summarise_desc(data2 = df.mmr.impute, w = "WEIGHT") |>
    mutate(ctryAbb = "All countries") |>
    select(ctryAbb, everything()),
  df.vci.impute |>
    group_by(ctryAbb) |>
    group_modify(~ summarise_desc(
      data1 = .x,
      data2 = df.mmr.impute |> filter(ctryAbb == .y$ctryAbb),
      w     = "WEIGHT"
    )) |>
    ungroup()
)


# ── Format and transpose ──────────────────────────────────────

desc_unw_fmt_T <- desc_unweighted |>
  rename(!!!rename_map) |>
  transpose_tbl() |>
  select(Variable, any_of(ctry_order))

desc_w_fmt_T <- desc_weighted |>
  rename(!!!rename_map) |>
  transpose_tbl() |>
  select(Variable, any_of(ctry_order))


# ── Export to Word ────────────────

sec_land <- block_section(
  prop_section(
    page_size    = page_size(orient = "landscape"),
    page_margins = page_mar(top = 0.5, bottom = 0.5, left = 0.5, right = 0.5),
    type         = "continuous"
  )
)

export_table <- function(tbl, title, path) {
  doc <- read_docx() |>
    body_add_par(title, style = "heading 1") |>
    body_add_flextable(flextable(tbl) |> autofit()) |>
    body_end_block_section(sec_land)
  print(doc, target = path)
}

export_table(
  desc_unw_fmt_T,
  "Table 1. Descriptive statistics (Unweighted)",
  paste0(outputs, "Table1_unweighted.docx")
)

export_table(
  desc_w_fmt_T,
  "Table 1. Descriptive statistics (Weighted)",
  paste0(outputs, "Table1_weighted.docx")
)

desc_unw_fmt_T
desc_w_fmt_T