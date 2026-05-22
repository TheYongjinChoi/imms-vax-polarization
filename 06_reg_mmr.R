# ==============================================================
# 05_reg_mmr.R
# Input   : df.mmr.impute
# Output  : Fig_MMR.svg, eSupp_regMMR.docx
# ==============================================================

df.mmr.impute <- read_stata("df_mmr_impute.dta")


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
  "<b>Basic goods+</b> <br>(Ref. ≤Basic goods) ",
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
crit <- qnorm(0.975)


# ── 2. Country-specific logistic regression ───────────────────

coef_all_mmr <- lapply(seq_along(clist1), function(i) {
  dat <- filter(df.mmr.impute, ctryTxt == clist1[i])
  m <- glm(
    as.formula(paste("vxMMR ~", rhs)),
    data = dat,
    family = binomial(link = "logit")
  )
  vc <- vcovCL(m, cluster = dat$ADM2)
  ct <- coeftest(m, vcov. = vc)

  as.data.frame(unclass(ct)) |>
    tibble::rownames_to_column("term") |>
    rename(estimate = Estimate, se = `Std. Error`, pValue = `Pr(>|z|)`) |>
    filter(!grepl("^factor\\(ADM2\\)", term), term != "(Intercept)") |>
    mutate(
      Label = labels,
      ctryTxt = clist1[i], # attach country label
      conf_low = exp(estimate - crit * se),
      conf_high = exp(estimate + crit * se),
      estimate = exp(estimate) # convert log-OR to OR
    ) |>
    select(term, Label, ctryTxt, estimate, se, conf_low, conf_high, pValue)
})


# ── 3. Helper ────────────────────────────────────────────────

make_cell_mmr <- function(cd, dim_idx, i) {
  grp_names <- if (dim_idx == 1) {
    c("pc_mod", "pc_con")
  } else {
    c("la_mod", "la_auth")
  }
  row_g <- bind_rows(
    filter(cd, term == group_def[[grp_names[1]]]$term),
    filter(cd, term == group_def[[grp_names[2]]]$term)
  )

  if (nrow(row_g) == 0) {
    return(
      plot_ly() |>
        layout(
          xaxis = list(
            type = "log",
            range = c(log10(0.15), log10(20)),
            tickvals = c(0.25, 0.5, 1, 2, 4, 8),
            ticktext = c("0.25", "0.5", "1", "2", "4", "8"),
            zeroline = FALSE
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
      # Cap text position so labels stay within plot area
      text_x = pmin(conf_high * 1.08, 8),
      text_y = ifelse(conf_high >= 8, y_dummy + 0.2, y_dummy),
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
    # Reference line at OR = 1
    add_segments(
      x = 1,
      xend = 1,
      y = -0.5,
      yend = 0.5,
      line = list(color = "black", width = 1),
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
      x = ~text_x,
      y = ~text_y,
      text = ~label_text,
      textposition = "middle right",
      textfont = fntlist$noto13,
      showlegend = FALSE,
      cliponaxis = FALSE
    ) |>
    layout(
      xaxis = list(
        title = "",
        type = "log",
        range = c(log10(0.15), log10(20)),
        tickvals = c(0.25, 0.5, 1, 2, 4, 8),
        ticktext = c("0.25", "0.5", "1", "2", "4", "8"),
        zeroline = FALSE,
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


# ── 4. Build grid ────────────────────────────────────────────

figs_flat_mmr <- unlist(
  lapply(seq_along(clist1), function(i) {
    list(
      make_cell_mmr(coef_all_mmr[[i]], 1, i),
      make_cell_mmr(coef_all_mmr[[i]], 2, i)
    )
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

col_annotations_mmr <- list(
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
    "<b>Odds ratio</b>",
    0.5,
    -0.02,
    fntlist$noto16,
    yanchor = "top"
  )
)

row_annotations_mmr <- lapply(seq_along(clist1), function(i) {
  make_annotation(
    clist1[i],
    x = -0.01,
    y = 1 - (i - 0.5) / n_countries,
    font = fntlist$noto14,
    xanchor = "right",
    yanchor = "middle"
  )
})


# ── 6. Combine and export ────────────────────────────────────

fig_mmr <- plotly::subplot(
  figs_flat_mmr,
  nrows = n_countries,
  shareX = TRUE,
  shareY = FALSE,
  titleX = FALSE,
  margin = 0.01
) |>
  layout(
    annotations = c(col_annotations_mmr, row_annotations_mmr),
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

orca(fig_mmr, "outputs_politics/Fig_MMR.svg")
fig_mmr


# ── 7. Supplementary regression table ────────────────────────

n_obs_df_mmr <- tibble(
  ctryTxt = clist1,
  Obs = sapply(clist1, function(cc) {
    nrow(filter(df.mmr.impute, ctryTxt == cc, !is.na(vxMMR)))
  })
)

df_wide_mmr <- bind_rows(coef_all_mmr) |>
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
  left_join(n_obs_df_mmr, by = "ctryTxt") |>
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

ft_mmr <- flextable(df_wide_mmr) |>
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
    "eSupplement 9. Full regression outputs for Figure 3",
    style = "heading 1"
  ) |>
  body_add_par("", style = "Normal") |>
  body_add_flextable(ft_mmr) |>
  print(target = "outputs_politics/eSupp_regMMR.docx")
