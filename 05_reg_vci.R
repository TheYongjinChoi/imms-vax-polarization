# ==============================================================
# 05_reg_vci.R
# Input   : df.vci.impute
# Output  : Fig_VCI.svg, eSupp_regVCI.docx
# ==============================================================

df.vci.impute <- read_stata("df_vci_impute.dta")


# ── 1. Shared settings ────────────────────────────────────────

xVars <- c(
  "factor(poRight3)",
  "factor(poAuth3)",
  "female",
  "edu",
  "income",
  "job",
  "factor(age)",
  "factor(rural)"
)
rhs <- paste(xVars, collapse = " + ")

labels <- c(
  " Moderate (P-C)",
  "Conservative",
  "  Moderate (L-A)",
  "Authoritarian",
  "<b>Female</b> (Ref. Other) ",
  "<b>Secondary edu+</b> <br>(Ref. <Secondary) ",
  "<b>Basic goods+</b> <br>(Ref. \u2264Basic goods) ",
  "<b>Employed</b> <br>(Ref. Unemployed) ",
  "35-44 ",
  "45+ ",
  "Peri-urban ",
  "Rural "
)

group_def <- list(
  pc_mod = list(term = "factor(poRight3)1", label = "Moderate (P-C)"),
  pc_con = list(term = "factor(poRight3)2", label = "Conservative"),
  la_mod = list(term = "factor(poAuth3)1", label = "Moderate (L-A)"),
  la_auth = list(term = "factor(poAuth3)2", label = "Authoritarian")
)

term_to_col <- c(
  "factor(poRight3)1" = "PC_Mod",
  "factor(poRight3)2" = "PC_Con",
  "factor(poAuth3)1" = "LA_Mod",
  "factor(poAuth3)2" = "LA_Auth",
  "female" = "Female",
  "edu" = "SecEdu",
  "income" = "BasicGoods",
  "job" = "Employed",
  "factor(age)1" = "Age3544",
  "factor(age)2" = "Age45p",
  "factor(rural)1" = "Periurban",
  "factor(rural)2" = "Rural"
)

n_countries <- length(clist1)


# ── 2. Country-specific regression ───────────────────────────

coef_all <- lapply(seq_along(clist1), function(i) {
  dat <- filter(df.vci.impute, ctryTxt == clist1[i])
  m <- feols(
    as.formula(paste("vci ~", rhs, " | ADM2")),
    data = dat,
    cluster = ~ADM2
  )
  tidy(m, conf.int = TRUE, conf.level = 0.95) |>
    rename(
      se = std.error,
      pValue = p.value,
      conf_low = conf.low,
      conf_high = conf.high
    ) |>
    mutate(Label = labels, ctryTxt = clist1[i]) |>
    select(term, Label, ctryTxt, estimate, se, conf_low, conf_high, pValue) |>
    filter(term != "(Intercept)")
})


# ── 3. Helper ──────────

make_cell <- function(cd, dim_idx, i) {
  grp_names <- if (dim_idx == 1) {
    c("pc_mod", "pc_con")
  } else {
    c("la_mod", "la_auth")
  }
  row_g <- bind_rows(
    filter(cd, term == group_def[[grp_names[1]]]$term),
    filter(cd, term == group_def[[grp_names[2]]]$term)
  )
  xaxis_title <- if (i == n_countries) "<b>Coefficient</b> (95% CI)" else ""

  if (nrow(row_g) == 0) {
    return(
      plot_ly() |>
        layout(
          xaxis = list(
            title = xaxis_title,
            range = c(-0.85, 0.85),
            zeroline = TRUE,
            zerolinecolor = "#aaa"
          ),
          yaxis = list(showticklabels = FALSE, range = c(-0.5, 0.5))
        )
    )
  }

  row_g <- row_g |>
    mutate(
      y_dummy = ifelse(
        Label %in% c("Conservative", "Authoritarian"),
        -0.25,
        0.25
      ),
      is_extreme = Label %in% c("Conservative", "Authoritarian"),
      sig = case_when(
        pValue < 0.001 ~ "***",
        pValue < 0.01 ~ "**",
        pValue < 0.05 ~ "*",
        TRUE ~ ""
      ),
      label_text = ifelse(
        sig != "",
        paste0(
          "<b>",
          format(round(estimate, 2), nsmall = 2),
          " [",
          format(round(conf_low, 2), nsmall = 2),
          ", ",
          format(round(conf_high, 2), nsmall = 2),
          "]",
          sig,
          "</b>"
        ),
        paste0(
          " ",
          format(round(estimate, 2), nsmall = 2),
          " [",
          format(round(conf_low, 2), nsmall = 2),
          ", ",
          format(round(conf_high, 2), nsmall = 2),
          "]"
        )
      )
    )

  row_mod <- filter(row_g, !is_extreme)
  row_ext <- filter(row_g, is_extreme)
  show_leg <- (i == 1 && dim_idx == 1)

  plot_ly() |>
    add_segments(
      data = row_g,
      x = ~conf_low,
      xend = ~conf_high,
      y = ~y_dummy,
      yend = ~y_dummy,
      line = list(color = "black", width = 0.5),
      showlegend = FALSE,
      hoverinfo = "none"
    ) |>
    add_markers(
      data = row_mod,
      x = ~estimate,
      y = ~y_dummy,
      name = "Moderates (P-C or L-A)",
      legendgroup = "moderates",
      showlegend = show_leg,
      marker = list(
        color = palettes$ClrGrey[3],
        symbol = "square",
        size = 10,
        line = list(color = "black", width = 0.5)
      )
    ) |>
    add_markers(
      data = row_ext,
      x = ~estimate,
      y = ~y_dummy,
      name = "Conservative or Authoritarian",
      legendgroup = "conservative",
      showlegend = show_leg,
      marker = list(
        color = "black",
        symbol = "square",
        size = 10,
        line = list(color = "black", width = 0.5)
      )
    ) |>
    add_text(
      data = row_g,
      x = ~ conf_high + 0.02,
      y = ~y_dummy,
      text = ~label_text,
      textposition = "middle right",
      textfont = fntlist$noto14,
      showlegend = FALSE,
      cliponaxis = FALSE
    ) |>
    layout(
      xaxis = list(
        title = xaxis_title,
        range = c(-0.85, 0.85),
        zeroline = TRUE,
        zerolinecolor = "#aaa",
        tickfont = fntlist$noto12
      ),
      yaxis = list(
        showticklabels = FALSE,
        range = c(-0.5, 0.5),
        showgrid = FALSE,
        zeroline = FALSE
      ),
      margin = list(t = 2, b = 2, l = 2, r = 2)
    )
}


# ── 4. Build grid ────────────

figs_flat <- unlist(
  lapply(seq_along(clist1), function(i) {
    list(make_cell(coef_all[[i]], 1, i), make_cell(coef_all[[i]], 2, i))
  }),
  recursive = FALSE
)


# ── 5. Annotations ───────────────────────────────────────────

make_annotation <- function(
  text,
  x,
  y,
  font,
  xanchor = "center",
  yanchor = "bottom"
) {
  list(
    text = text,
    x = x,
    y = y,
    xref = "paper",
    yref = "paper",
    xanchor = xanchor,
    yanchor = yanchor,
    font = font,
    showarrow = FALSE
  )
}

col_annotations <- list(
  make_annotation(
    "<b>A. Progressive\u2013Conservative orientation</b><br>(Ref. Progressive)",
    0.25,
    1.05,
    fntlist$noto18
  ),
  make_annotation(
    "<b>B. Libertarian\u2013Authoritarian orientation</b><br>(Ref. Libertarian)",
    0.75,
    1.05,
    fntlist$noto18
  ),
  make_annotation(
    "<b>Regression coefficients</b>",
    0.5,
    -0.02,
    fntlist$noto16,
    yanchor = "top"
  )
)

row_annotations <- lapply(seq_along(clist1), function(i) {
  make_annotation(
    clist1[i],
    x = -0.01,
    y = 1 - (i - 0.5) / n_countries,
    font = fntlist$noto14,
    xanchor = "right",
    yanchor = "middle"
  )
})


# ── 6. Combine and export ───────────────────────

fig_vci <- plotly::subplot(
  figs_flat,
  nrows = n_countries,
  shareX = TRUE,
  shareY = FALSE,
  titleX = FALSE,
  margin = 0.01
) |>
  layout(
    annotations = c(col_annotations, row_annotations),
    width = 1200,
    height = 1400,
    margin = list(t = 120, l = 140, r = 40, b = 120),
    legend = list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = -0.04,
      yanchor = "top",
      font = fntlist$noto14,
      bgcolor = "rgba(0,0,0,0)",
      bordercolor = "rgba(0,0,0,0)"
    )
  )

orca(fig_vci, "outputs_politics/Fig_VCI.svg")
fig_vci


# ── 7. Supplementary regression table ────────────────────────

n_obs_df <- tibble(
  ctryTxt = clist1,
  Obs = sapply(clist1, function(cc) {
    feols(
      as.formula(paste("vci ~", rhs, " | ADM2")),
      data = filter(df.vci.impute, ctryTxt == cc),
      cluster = ~ADM2
    )$nobs
  })
)

df_wide <- bind_rows(coef_all) |>
  mutate(
    Label = Label |> str_remove_all("<b>|</b>|<br>") |> str_trim(),
    sig = case_when(
      pValue < 0.001 ~ "***",
      pValue < 0.01 ~ "**",
      pValue < 0.05 ~ "*",
      TRUE ~ ""
    ),
    cell_text = paste0(
      format(round(estimate, 2), nsmall = 2),
      sig,
      "\n",
      "[",
      format(round(conf_low, 2), nsmall = 2),
      ", ",
      format(round(conf_high, 2), nsmall = 2),
      "]"
    )
  ) |>
  filter(term %in% names(term_to_col)) |>
  mutate(col_name = term_to_col[term]) |>
  select(ctryTxt, col_name, cell_text) |>
  pivot_wider(names_from = col_name, values_from = cell_text) |>
  left_join(n_obs_df, by = "ctryTxt") |>
  rename(Country = ctryTxt) |>
  select(
    Country,
    PC_Mod,
    PC_Con,
    LA_Mod,
    LA_Auth,
    Female,
    SecEdu,
    BasicGoods,
    Employed,
    Age3544,
    Age45p,
    Periurban,
    Rural,
    Obs
  )

ft <- flextable(df_wide) |>
  set_header_labels(
    Country = "Country",
    PC_Mod = "Moderate",
    PC_Con = "Conservative",
    LA_Mod = "Moderate",
    LA_Auth = "Authoritarian",
    Female = "Female\n(Ref. Other)",
    SecEdu = "Secondary\nedu+\n(Ref. <Secondary)",
    BasicGoods = "Basic goods+\n(Ref. \u2264Basic goods)",
    Employed = "Employed\n(Ref. Other)",
    Age3544 = "35-44",
    Age45p = "45+",
    Periurban = "Peri-urban",
    Rural = "Rural",
    Obs = "Obs."
  ) |>
  add_header_row(
    values = c(
      "Country",
      "Progressive\u2013Conservative\n(Ref. Progressive)",
      "Libertarian\u2013Authoritarian\n(Ref. Libertarian)",
      "Female\n(Ref. Other)",
      "Secondary edu+",
      "Basic goods+",
      "Employed\n(Ref. Other)",
      "Age\n(Ref. 18\u201334)",
      "Area of residence\n(Ref. Urban)",
      "Obs."
    ),
    colwidths = c(1, 2, 2, 1, 1, 1, 1, 2, 2, 1)
  ) |>
  theme_booktabs() |>
  fontsize(size = 8, part = "all") |>
  font(fontname = "Arial", part = "all") |>
  align(align = "center", part = "header") |>
  align(j = 1, align = "left", part = "body") |>
  align(j = 2:14, align = "center", part = "body") |>
  bold(part = "header") |>
  valign(valign = "top", part = "body") |>
  hline_top(border = fp_border(width = 1.5), part = "header") |>
  hline_bottom(border = fp_border(width = 1.5), part = "header") |>
  hline_bottom(border = fp_border(width = 1.5), part = "body") |>
  width(j = 1, width = 1.00) |>
  width(j = 2:5, width = 0.85) |>
  width(j = 6:9, width = 0.75) |>
  width(j = 10:13, width = 0.65) |>
  width(j = 14, width = 0.50)

read_docx() |>
  body_add_par(
    "eSupplement 7. Full regression outputs for Figure 2",
    style = "heading 1"
  ) |>
  body_add_par("", style = "Normal") |>
  body_add_flextable(ft) |>
  print(target = "outputs_politics/eSupp_regVCI.docx")
