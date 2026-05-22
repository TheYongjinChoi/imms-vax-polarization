# ==============================================================
# 06_benchmark.R
# Input   : WVS_Cross-National_Wave_7_Stata_v5_0.dta, df.imms
# Output  : df_imp_supIMMS.dta, df_imp_supWVS.dta,
#           eSupp_Benchmark_desc.docx,
#           eSupp_Benchmark1_reg.jpg, eSupp_Benchmark1_dist.jpg,
#           eSupp_Benchmark2_reg.jpg, eSupp_Benchmark2_dist.jpg
# ==============================================================


# ── 1. Load and recode WVS data ───────────────────────────────

country_map_wvs <- c(
  "8"="Albania", "20"="Andorra", "32"="Argentina", "51"="Armenia",
  "36"="Australia", "40"="Austria", "31"="Azerbaijan", "50"="Bangladesh",
  "112"="Belarus", "68"="Bolivia", "70"="Bosnia Herzegovina", "76"="Brazil",
  "100"="Bulgaria", "124"="Canada", "152"="Chile", "156"="China",
  "170"="Colombia", "909"="Northern Ireland", "191"="Croatia", "196"="Cyprus",
  "203"="Czechia", "208"="Denmark", "218"="Ecuador", "818"="Egypt",
  "233"="Estonia", "231"="Ethiopia", "246"="Finland", "250"="France",
  "268"="Georgia", "276"="Germany", "826"="UK", "300"="Greece",
  "320"="Guatemala", "344"="Hong Kong", "348"="Hungary", "352"="Iceland",
  "360"="Indonesia", "364"="Iran", "368"="Iraq", "380"="Italy",
  "392"="Japan", "400"="Jordan", "398"="Kazakhstan", "404"="Kenya",
  "417"="Kyrgyzstan", "428"="Latvia", "422"="Lebanon", "434"="Libya",
  "440"="Lithuania", "446"="Macao SAR", "458"="Malaysia", "462"="Maldives",
  "484"="Mexico", "496"="Mongolia", "499"="Montenegro", "504"="Morocco",
  "104"="Myanmar", "528"="Netherlands", "554"="New Zealand", "558"="Nicaragua",
  "566"="Nigeria", "807"="North Macedonia", "578"="Norway", "586"="Pakistan",
  "604"="Peru", "608"="Philippines", "616"="Poland", "620"="Portugal",
  "630"="Puerto Rico", "642"="Romania", "643"="Russia", "688"="Serbia",
  "702"="Singapore", "703"="Slovakia", "705"="Slovenia",
  "410"="Republic of Korea", "724"="Spain", "752"="Sweden",
  "756"="Switzerland", "158"="Taiwan ROC", "762"="Tajikistan",
  "764"="Thailand", "788"="Tunisia", "792"="Turkey", "804"="Ukraine",
  "840"="USA", "858"="Uruguay", "862"="Venezuela", "704"="Viet Nam",
  "716"="Zimbabwe"
)

df.wvs <- read_stata(
  "WVS_Cross-National_Wave_7_Stata_v5_0.dta"
) |>
  mutate(ctryTxt = country_map_wvs[as.character(B_COUNTRY)]) |>
  filter(ctryTxt %in% unique(df.imms$ctryTxt), ctryTxt != "Ethiopia") |>
  filter(Q274 >= 1) |>
  mutate(across(c(Q262, Q260, Q275, Q289, Q66, Q240, Q235),
                ~ as.numeric(as.character(.)))) |>
  mutate(
    age_recode = car::recode(Q262, "17:34=0; 35:44=1; 45:103=2; -5:-1=NA"),
    female     = car::recode(Q260, "1=0; 2=1; -5:-1=NA"),
    edu        = car::recode(Q275, "0:3=0; 4:8=1; -5:-1=NA"),
    havRel     = car::recode(Q289, "0=0; 1:9=1; -5:-1=NA"),
    trPress    = car::recode(Q66,  "1:2=0; 3:4=1; -5:-1=NA"),
    # Progressive-conservative: 10-point scale and binary
    poRight10  = car::recode(Q240, "1=1; 2=2; 3=3; 4=4; 5=5; 6=6; 7=7; 8=8; 9=9; 10=10; -5:0=NA"),
    poRight    = car::recode(Q240, "1:5=0; 6:10=1; -5:-1=NA"),
    # Libertarian-authoritarian: 4-point reversed scale and binary
    poAuth4    = car::recode(Q235, "1=3; 2=2; 3=1; 4=0; -5:-1=NA"),
    poAuth     = car::recode(Q235, "1:2=1; 3:4=0; -5:-1=NA")
  ) |>
  mutate(across(c(age_recode, female, edu, havRel, trPress,
                  poRight10, poRight, poAuth4, poAuth), factor)) |>
  droplevels()


# ── 2. MICE imputation ────────────────────────────────────────
# Pooled imputation (country as predictor, not imputed)

run_pooled_mice <- function(df, varsOrd, varsBin, age_var = "age") {
  df <- df |> mutate(ctryFactor = as.factor(ctryTxt))
  vars     <- c(varsOrd, varsBin, "ctryFactor")
  vars_use <- vars[vars %in% names(df)]
  vars_use <- vars_use[colSums(!is.na(df[vars_use])) > 0]

  df_imp <- df |>
    dplyr::select(all_of(vars_use)) |>
    sjlabelled::remove_all_labels() |>
    mutate(
      across(intersect(varsOrd,        vars_use), ~ ordered(.x)),
      across(intersect(varsBin,        vars_use), ~ factor(.x)),
      across(intersect("ctryFactor",   vars_use), ~ factor(.x))
    ) |>
    as.data.frame()

  df_rest <- df |> dplyr::select(-all_of(vars))

  meth <- mice::make.method(df_imp)
  meth[] <- ""
  meth[intersect(varsOrd, vars_use)] <- "polr"
  meth[intersect(varsBin, vars_use)] <- "logreg"
  meth["ctryFactor"]                 <- ""   # predictor only

  pred <- mice::make.predictorMatrix(df_imp)
  diag(pred) <- 0
  pred["ctryFactor", ] <- 0

  imp <- mice::mice(df_imp, m = 10, maxit = 30, seed = 123,
                    method = meth, predictorMatrix = pred,
                    printFlag = FALSE)

  dplyr::bind_cols(mice::complete(imp), df_rest) |>
    mutate(
      across(where(is.ordered), ~ as.numeric(as.character(.x))),
      across(where(is.factor),  ~ as.character(.x))
    )
}

# IMMS benchmark sample
df.imp.supIMMS <- run_pooled_mice(
  df      = df.imms,
  varsOrd = c("poRight6", "poAuth6", "age"),
  varsBin = c("female", "edu", "havRel", "trPress")
) |>
  mutate(
    poRight = if_else(as.numeric(poRight6) >= 4, 1L, 0L),
    poAuth  = if_else(as.numeric(poAuth6)  >= 4, 1L, 0L),
    across(c(female, age, edu, havRel, trPress), as.numeric)
  )

write_dta(df.imp.supIMMS, "df_imp_supIMMS.dta")

# WVS benchmark sample
df.imp.supWVS <- run_pooled_mice(
  df      = df.wvs,
  varsOrd = c("poRight10", "poAuth4", "age_recode"),
  varsBin = c("female", "edu", "havRel", "trPress")
) |>
  mutate(
    poRight = if_else(as.numeric(poRight10) >= 6,  1L, 0L),
    poAuth  = if_else(as.numeric(poAuth4)   >= 2,  1L, 0L),
    age     = as.numeric(age_recode),
    across(c(female, edu, havRel, trPress), as.numeric)
  )

write_dta(df.imp.supWVS, "df_imp_supWVS.dta")

df.imp.supIMMS <- read_stata("df_imp_supIMMS.dta")
df.imp.supWVS  <- read_stata("df_imp_supWVS.dta") |>
  mutate(poAuth = if_else(as.numeric(poAuth4) >= 2, 1L, 0L))


# ── 3. Descriptive statistics table ──────────────────────────

cat_summary <- function(df, var, labels) {
  df |>
    count(.data[[var]]) |>
    mutate(
      label = labels[as.character(.data[[var]])],
      stat  = paste0(n, " (", sprintf("%.1f", n / sum(n) * 100), "%)")
    ) |>
    select(label, stat)
}

build_desc_rows <- function(dat, age_var = "age") {
  bind_rows(
    tibble(label = "N (observations)",           stat = as.character(nrow(dat))),
    tibble(label = "Political orientation, n (%)", stat = ""),
    cat_summary(dat, "poRight", c("1" = "  Conservative")),
    cat_summary(dat, "poAuth",  c("1" = "  Support for media control")),
    tibble(label = "Gender, n (%)", stat = ""),
    cat_summary(dat, "female", c("0" = "  Male", "1" = "  Female")),
    tibble(label = "Age group, n (%)", stat = ""),
    cat_summary(dat, age_var,
                c("0" = "  18–34", "1" = "  35–44", "2" = "  45+")),
    cat_summary(dat, "havRel",  c("1" = "  Has a religion, n (%)")),
    cat_summary(dat, "edu",     c("1" = "  Secondary or higher, n (%)")),
    cat_summary(dat, "trPress", c("1" = "  Trusts the press, n (%)"))
  )
}

imms_rows <- build_desc_rows(df.imp.supIMMS, age_var = "age")
wvs_rows  <- build_desc_rows(df.imp.supWVS,  age_var = "age_recode")

tbl <- tibble(` ` = imms_rows$label, IMMS = imms_rows$stat,
              WVS = wvs_rows$stat) |>
  filter(!is.na(` `))

header_rows <- which(tbl$` ` %in%
  c("N (observations)", "Political orientation, n (%)",
    "Gender, n (%)", "Age group, n (%)"))

ft_desc <- flextable(tbl) |>
  set_header_labels(` ` = "", IMMS = "IMMS", WVS = "WVS") |>
  bold(i = header_rows, j = 1) |> bold(part = "header") |>
  width(j = 1, width = 3.0) |> width(j = 2:3, width = 1.8) |>
  align(j = 2:3, align = "center", part = "all") |>
  hline_top(part = "header", border = fp_border(width = 1.5)) |>
  hline_bottom(part = "header", border = fp_border(width = 1.0)) |>
  hline_bottom(part = "body",   border = fp_border(width = 1.5)) |>
  fontsize(size = 10, part = "all") |>
  font(fontname = "Times New Roman", part = "all") |>
  set_caption("Descriptive statistics: IMMS and WVS analytic samples") |>
  theme_booktabs()

read_docx() |>
  body_add_par("Descriptive Statistics", style = "heading 1") |>
  body_add_flextable(ft_desc) |>
  print(target = paste0(outputs, "eSupp_Benchmark_desc.docx"))

ft_desc


# ── 4. Helpers for regression and distribution plots ──────────

# Compute stabilized IPW weights
compute_sipw <- function(df, age_var) {
  df <- df |> mutate(ctryFactor = as.factor(ctryTxt))
  p_marg <- df |> count(ctryFactor) |> mutate(p_marg = n / sum(n))
  fml    <- as.formula(paste0(
    "ctryFactor ~ factor(", age_var, ") + factor(female) + ",
    "factor(edu) + factor(havRel) + factor(trPress)"
  ))
  ps_mod  <- multinom(fml, data = df, trace = FALSE)
  p_denom <- predict(ps_mod, type = "probs")
  cols    <- colnames(p_denom)
  denom   <- p_denom[cbind(seq_len(nrow(df)),
                           match(as.character(df$ctryFactor), cols))]
  numer   <- p_marg$p_marg[match(as.character(df$ctryFactor),
                                 as.character(p_marg$ctryFactor))]
  df |> mutate(sipw = pmin(pmax(numer / denom, 0.1), 10))
}

df.imp.supIMMS <- compute_sipw(df.imp.supIMMS, age_var = "age")
df.imp.supWVS  <- compute_sipw(df.imp.supWVS,  age_var = "age_recode")

# Rename model terms to readable labels
rename_terms <- function(term, age_var = "age") {
  case_when(
    term == paste0("factor(", age_var, ")1") ~ "Age: 35-44",
    term == paste0("factor(", age_var, ")2") ~ "Age: 45+",
    term == "factor(female)1"                ~ "Female",
    term == "factor(edu)1"                   ~ "Secondary education",
    term == "factor(havRel)1"                ~ "Having a religion",
    term == "factor(trPress)1"               ~ "Trust the press",
    TRUE ~ term
  )
}

# Extract SIPW-weighted logistic regression coefficients
get_coefs <- function(df, outcome, age_var, source_label) {
  fml <- as.formula(paste0(
    outcome, " ~ factor(", age_var, ") + factor(female) + ",
    "factor(edu) + factor(havRel) + factor(trPress)"
  ))
  m <- glm(fml, data = df, family = binomial(), weights = sipw)
  tidy(m, conf.int = TRUE) |>
    filter(term != "(Intercept)") |>
    mutate(
      source   = source_label,
      term     = rename_terms(term, age_var),
      estimate = exp(estimate),
      conf.low = exp(conf.low),
      conf.high = exp(conf.high),
      sig = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01  ~ "**",
        p.value < 0.05  ~ "*",
        TRUE            ~ ""
      )
    )
}

# Build forest plot (IMMS vs WVS side-by-side)
make_forest_plot <- function(coef_all, title_text) {
  term_order <- c("Age: 35-44", "Age: 45+", "Female",
                  "Secondary education", "Having a religion",
                  "Trust the press")
  coef_all <- coef_all |>
    filter(term %in% term_order) |>
    mutate(term = factor(term, levels = term_order))

  d_imms <- filter(coef_all, source == "IMMS")
  d_wvs  <- filter(coef_all, source == "WVS")

  x_bound <- max(max(coef_all$conf.high, na.rm = TRUE),
                 1 / min(coef_all$conf.low,  na.rm = TRUE))
  x_range <- c(1 / x_bound - 0.05, x_bound + 0.05)

  col_imms <- "#1f77b4"
  col_wvs  <- "#d62728"

  plot_ly() |>
    add_segments(x = 1, xend = 1, y = 0.5,
                 yend = length(term_order) + 0.5,
                 line = list(color = "grey70", dash = "dash", width = 1),
                 showlegend = FALSE, hoverinfo = "none") |>
    add_segments(data = d_imms, x = ~conf.low, xend = ~conf.high,
                 y = ~ as.numeric(term) + 0.15,
                 yend = ~ as.numeric(term) + 0.15,
                 line = list(color = col_imms, width = 2),
                 showlegend = FALSE, hoverinfo = "none") |>
    add_segments(data = d_wvs, x = ~conf.low, xend = ~conf.high,
                 y = ~ as.numeric(term) - 0.15,
                 yend = ~ as.numeric(term) - 0.15,
                 line = list(color = col_wvs, width = 2),
                 showlegend = FALSE, hoverinfo = "none") |>
    add_markers(data = d_imms, x = ~estimate,
                y = ~ as.numeric(term) + 0.15,
                marker = list(color = col_imms, size = 8, symbol = "circle"),
                name = "Study sample", legendgroup = "Study sample") |>
    add_markers(data = d_wvs, x = ~estimate,
                y = ~ as.numeric(term) - 0.15,
                marker = list(color = col_wvs, size = 8, symbol = "diamond"),
                name = "WVS", legendgroup = "WVS") |>
    add_annotations(data = coef_all,
                    x = ~ conf.high + 0.03,
                    y = ~ as.numeric(term) +
                          if_else(source == "IMMS", 0.15, -0.15),
                    text = ~sig, showarrow = FALSE,
                    font = fntlist$noto12, xanchor = "left") |>
    plotly::layout(
      title  = list(text = title_text, font = fntlist$noto14),
      xaxis  = list(title = "Odds ratio (95% CI)", range = x_range,
                    zeroline = FALSE, font = fntlist$noto12),
      yaxis  = list(tickvals = seq_along(term_order),
                    ticktext = rev(term_order), title = "",
                    font = fntlist$noto13),
      legend = list(orientation = "h", x = 0.8, y = 0.2,
                    font = fntlist$noto13),
      plot_bgcolor = "white", paper_bgcolor = "white",
      margin = list(l = 160, r = 60, t = 80, b = 60)
    )
}

# Build distribution comparison histograms (IMMS vs benchmark)
make_dist_plot <- function(d_imms, d_bench, xbins_imms, xbins_bench,
                           tickvals_bench, save_path) {
  common_ctry <- intersect(unique(d_imms$ctryTxt), unique(d_bench$ctryTxt))
  d_imms  <- filter(d_imms,  ctryTxt %in% common_ctry)
  d_bench <- filter(d_bench, ctryTxt %in% common_ctry)
  ctry_list <- c("Pooled", sort(common_ctry))
  n_ctry    <- length(ctry_list)

  all_panels <- vector("list", n_ctry * 2)
  panel_labels <- c("A", LETTERS[2:n_ctry])

  for (i in seq_along(ctry_list)) {
    ctry         <- ctry_list[i]
    display_name <- if (ctry == "Pooled") "All countries" else ctry
    if (ctry == "Republic of Korea") display_name <- "ROK"
    di       <- if (ctry == "Pooled") d_imms  else filter(d_imms,  ctryTxt == ctry)
    db       <- if (ctry == "Pooled") d_bench else filter(d_bench, ctryTxt == ctry)
    show_leg <- (i == 1)

    p_imms <- plot_ly(
      x = di$value, type = "histogram", histnorm = "probability",
      name = "Study sample", showlegend = show_leg,
      legendgroup = "Study sample",
      marker = list(color = "rgba(31,119,180,0.65)",
                    line  = list(color = "rgba(31,119,180,1)", width = 1)),
      xbins = xbins_imms
    ) |>
      plotly::layout(
        xaxis = list(tickvals = seq_len(xbins_imms$end - 0.5),
                     range = c(xbins_imms$start, xbins_imms$end),
                     tickfont = list(size = 7), title = ""),
        yaxis = list(tickformat = ".0%", tickfont = list(size = 7),
                     title = "", range = c(0, 0.69)),
        annotations = list(list(
          x = 0, y = 0.9, xref = "paper", yref = "paper",
          text = paste0("<b>", panel_labels[i], ". ", display_name, "</b>"),
          showarrow = FALSE, font = fntlist$noto13,
          xanchor = "left", yanchor = "top"
        ))
      )

    p_bench <- plot_ly(
      x = db$value, type = "histogram", histnorm = "probability",
      name = "Benchmark (WVS)", showlegend = show_leg,
      legendgroup = "WVS",
      marker = list(color = "rgba(214,39,40,0.65)",
                    line  = list(color = "rgba(214,39,40,1)", width = 1)),
      xbins = xbins_bench
    ) |>
      plotly::layout(
        xaxis = list(tickvals = tickvals_bench,
                     range = c(xbins_bench$start, xbins_bench$end),
                     tickfont = list(size = 7), title = ""),
        yaxis = list(tickformat = ".0%", tickfont = list(size = 7),
                     title = "", range = c(0, 0.69))
      )

    all_panels[[2 * i - 1]] <- p_imms
    all_panels[[2 * i]]     <- p_bench
  }

  n_per_row   <- 5
  n_cols      <- n_per_row * 2
  n_rows      <- ceiling(n_ctry / n_per_row)
  total_slots <- n_rows * n_cols
  panels      <- vector("list", total_slots)

  for (i in seq_len(n_ctry)) {
    row_i    <- ceiling(i / n_per_row)
    col_off  <- ((i - 1) %% n_per_row) * 2
    panels[[(row_i - 1) * n_cols + col_off + 1]] <- all_panels[[2 * i - 1]]
    panels[[(row_i - 1) * n_cols + col_off + 2]] <- all_panels[[2 * i]]
  }

  empty_panel <- plotly::plot_ly() |>
    plotly::layout(xaxis = list(visible = FALSE),
                   yaxis = list(visible = FALSE),
                   paper_bgcolor = "white", plot_bgcolor = "white")

  for (j in seq_len(total_slots)) {
    if (is.null(panels[[j]])) panels[[j]] <- empty_panel
  }

  fig <- do.call(plotly::subplot,
                 c(panels, list(nrows = n_rows, shareX = FALSE,
                                shareY = FALSE, margin = 0.01))) |>
    plotly::layout(
      plot_bgcolor = "white", paper_bgcolor = "white",
      legend = list(orientation = "h", x = 0.75, y = 0.1,
                    xanchor = "center", yanchor = "bottom",
                    bgcolor = "rgba(255,255,255,0.8)",
                    bordercolor = "lightgrey", borderwidth = 1)
    ) |>
    plotly::config(responsive = FALSE)

  htmlwidgets::saveWidget(fig, "temp.html", selfcontained = TRUE)
  webshot2::webshot("temp.html", save_path, vwidth = 1400,
                    vheight = 1000, zoom = 3)
  fig
}

save_fig <- function(fig, path, vwidth = 1000, vheight = 600) {
  htmlwidgets::saveWidget(fig, "temp.html", selfcontained = TRUE)
  webshot2::webshot("temp.html", path, vwidth = vwidth,
                    vheight = vheight, zoom = 3)
  fig
}


# ── 5. Progressive-conservative dimension ────────────────────

coef_pc <- bind_rows(
  get_coefs(df.imp.supIMMS, "poRight", "age",        "IMMS"),
  get_coefs(df.imp.supWVS,  "poRight", "age_recode", "WVS")
)

fig_pc_reg <- make_forest_plot(
  coef_pc,
  "Predictors of Political Conservatism: IMMS vs WVS<br><sup>Logistic regression (OR, 95% CI) — Stabilized IPW | Complete cases</sup>"
)
save_fig(fig_pc_reg, paste0(outputs, "eSupp_Benchmark1_reg.jpg"))

fig_pc_dist <- make_dist_plot(
  d_imms  = mutate(df.imp.supIMMS, value = poRight6),
  d_bench = mutate(df.imp.supWVS,  value = as.numeric(poRight10)),
  xbins_imms  = list(start = 0.5, end = 6.5,  size = 1),
  xbins_bench = list(start = 0.5, end = 10.5, size = 1),
  tickvals_bench = 1:10,
  save_path = paste0(outputs, "eSupp_Benchmark1_dist.jpg")
)


# ── 6. Libertarian-authoritarian dimension ────────────────────

coef_la <- bind_rows(
  get_coefs(df.imp.supIMMS, "poAuth", "age",        "IMMS"),
  get_coefs(df.imp.supWVS,  "poAuth", "age_recode", "WVS")
)

fig_la_reg <- make_forest_plot(
  coef_la,
  "Predictors of Authoritarianism: IMMS vs WVS<br><sup>Logistic regression (OR, 95% CI) — Stabilized IPW | Complete cases</sup>"
)
save_fig(fig_la_reg, paste0(outputs, "eSupp_Benchmark2_reg.jpg"))

fig_la_dist <- make_dist_plot(
  d_imms  = mutate(df.imp.supIMMS, value = poAuth6),
  d_bench = mutate(df.imp.supWVS,  value = as.numeric(poAuth4) + 1),
  xbins_imms  = list(start = 0.5, end = 6.5, size = 1),
  xbins_bench = list(start = 0.5, end = 4.5, size = 1),
  tickvals_bench = 1:4,
  save_path = paste0(outputs, "eSupp_Benchmark2_dist.jpg")
)