# ==============================================================
# 07_density.R
# Input   : df.vci.impute
# Output  : Fig_Density.svg
# ==============================================================

df.vci.impute <- read_stata("df_vci_impute.dta")


# ── 1. Shared settings ────────────────────────────────────────

width <- 1400

xVars <- c(
  "factor(poRight3)", "factor(poAuth3)",
  "female", "edu", "income", "job",
  "factor(age)", "factor(rural)"
)
rhs <- paste(xVars, collapse = " + ")

labels <- c(
  " Moderate (P-C)", "Conservative",
  "  Moderate (L-A)", "Authoritarian",
  "<b>Female</b> (Ref. Other) ",
  "<b>Secondary edu+</b> <br>(Ref. <Secondary) ",
  "<b>Basic goods+</b> <br>(Ref. ≤Basic goods) ",
  "<b>Employed</b> <br>(Ref. Unemployed) ",
  "35-44 ", "45+ ",
  "Peri-urban ", "Rural "
)

# Kernel density colours: progressive, moderate, conservative
base_cols <- c(palettes$ClrBlueRed2[1],
               palettes$ClrGrey[4],
               palettes$ClrBlueRed2[5])

to_rgba <- function(hex, alpha = 0.35) {
  rgb <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.3f)", rgb[1,1], rgb[2,1], rgb[3,1], alpha)
}


# ── 2. Helper: build one density + coefficient panel ──────────
# orientation : "PC" (progressive-conservative) or
#               "LA" (libertarian-authoritarian)
# coef_rows   : row indices in tmp2 for the coefficient strip

make_density_fig <- function(dat, coef_df, orientation,
                             base_cols, coef_rows) {

  po_var <- if (orientation == "PC") "poRight3" else "poAuth3"

  # Section headers for the two political dimensions
  hdr_main  <- if (orientation == "PC")
    "<b>Prog–Cons</b> <br>(Ref. Progressive)"
  else
    "<b>Auth–Lib</b> <br>(Ref. Libertarian)"
  hdr_other <- if (orientation == "PC")
    "<b>Auth–Lib</b> <br>(Ref. Libertarian)"
  else
    "<b>Prog–Cons</b> <br>(Ref. Progressive)"

  # Coefficient strip table
  tmp <- coef_df |>
    filter(str_starts(term, "factor\\(po")) |>
    select(term, Label, estimate, se, pValue) |>
    add_row(term = "", Label = hdr_main,
            estimate = 100, se = NA, pValue = 100, .before = 1) |>
    add_row(term = "", Label = " ",
            estimate = 100, se = NA, pValue = 100, .before = 4) |>
    add_row(term = "", Label = hdr_other,
            estimate = 100, se = NA, pValue = 100, .before = 5) |>
    mutate(
      conf_low   = estimate - 1.96 * se,
      conf_high  = estimate + 1.96 * se,
      sig        = case_when(
        pValue < 0.001 ~ "***",
        pValue < 0.01  ~ "**",
        pValue < 0.05  ~ "*",
        TRUE           ~ ""
      ),
      pad        = case_when(
        estimate > 1   ~ "  ",
        estimate > 0.3 ~ "    ",
        estimate > 0.1 ~ "          ",
        TRUE           ~ " "
      ),
      label_text = ifelse(
        sig != "",
        paste0(pad, format(round(estimate, 2), nsmall = 2), sig),
        ""
      ),
      y_pos  = row_number(),
      Label2 = as.character(Label)
    )

  # Kernel densities by group (0 = prog/lib, 1 = mod, 2 = cons/auth)
  lv_dat    <- c("0", "1", "2")
  cols      <- setNames(base_cols[seq_along(lv_dat)], lv_dat)
  dens_list <- list()

  for (g in lv_dat) {
    suby <- dat$vci[as.character(dat[[po_var]]) == g]
    if (length(suby) < 2 || dplyr::n_distinct(suby) < 2) next
    d         <- density(suby, from = -2, to = 2, bw = 0.4, n = 128)
    dens_list[[g]] <- tibble(group = g, x = d$x, y = d$y)
  }
  if (length(dens_list) == 0) return(NULL)

  dens_df <- bind_rows(dens_list)

  # Build figure: density ribbons + coefficient strip
  fig <- plot_ly()

  for (g in c("2", "1", "0")) {
    sub   <- filter(dens_df, group == g)
    col_g <- if (!is.na(cols[g])) cols[g] else "#999999"
    fig   <- fig |>
      add_ribbons(
        data = sub, x = ~x, ymin = 0, ymax = ~y,
        fillcolor  = to_rgba(col_g, 0.35),
        line       = list(color = "rgba(0,0,0,0)"),
        showlegend = FALSE, inherit = FALSE,
        name       = paste(po_var, "=", g)
      ) |>
      add_lines(
        data = sub, x = ~x, y = ~y,
        line       = list(color = col_g, width = 2),
        showlegend = FALSE, inherit = FALSE,
        name       = paste(po_var, "=", g)
      )
  }

  fig <- fig |>
    add_segments(
      data  = tmp[coef_rows, ],
      x = ~conf_low, xend = ~conf_high,
      y = ~y_pos,    yend = ~y_pos,
      xaxis = "x2",  yaxis = "y2",
      line  = list(color = "black", width = 1),
      showlegend = FALSE, inherit = FALSE
    ) |>
    add_markers(
      data  = tmp[coef_rows, ],
      x = ~estimate, y = ~y_pos,
      xaxis = "x2",  yaxis = "y2",
      marker = list(symbol = "square", size = 5,
                    color  = palettes$ClrBlueRed[1],
                    line   = list(color = "black", width = 0.5)),
      text         = ~label_text,
      textposition = "middle right",
      textfont     = fntlist$noto14,
      cliponaxis   = FALSE,
      showlegend   = FALSE, inherit = FALSE
    ) |>
    layout(
      xaxis  = list(title = " ", range = c(-2, 2),
                    tickvals = -2:2, zeroline = FALSE),
      yaxis  = list(title = " ", range = c(0, 0.9),
                    domain = c(0.23, 1),
                    showticklabels = FALSE, ticks = "",
                    showgrid = FALSE, showline = FALSE),
      xaxis2 = list(title = "", showticklabels = FALSE,
                    range = c(-0.7, 0.7), showgrid = FALSE,
                    domain = c(0, 1), anchor = "y2"),
      yaxis2 = list(domain = c(0, 0.20), anchor = "x2",
                    showgrid = FALSE, showticklabels = FALSE,
                    ticks = "", tickmode = "array",
                    ticktext = tmp$Label2, autorange = "reversed"),
      showlegend = FALSE
    )

  fig
}


# ── 3. Helper: run regression and build density panel ─────────

run_country <- function(ctry, orientation, coef_rows) {
  dat <- df.vci.impute |>
    filter(ctryTxt == ctry, !is.na(vci))
  if (nrow(dat) < 2 || dplyr::n_distinct(dat$vci) < 2) return(NULL)

  m <- feols(as.formula(paste("vci ~", rhs, " | ADM2")),
             data = dat, cluster = ~ADM2)

  coef_df <- tidy(m, conf.int = TRUE, conf.level = 0.95) |>
    rename(se = std.error, pValue = p.value,
           conf_low = conf.low, conf_high = conf.high) |>
    mutate(Label = labels, ctryTxt = ctry) |>
    select(term, Label, estimate, se, conf_low, conf_high, pValue) |>
    filter(term != "(Intercept)")

  fig <- make_density_fig(dat, coef_df, orientation, base_cols, coef_rows)
  if (is.null(fig)) return(NULL)

  list(fig = fig, coef_df = coef_df)
}


# ── 4. Loop over countries ────────────────────────────────────

fig_list1 <- list()   # P-C panels
fig_list2 <- list()   # L-A panels
df_list1  <- list()
df_list2  <- list()

for (ctry in clist1) {
  res_pc <- run_country(ctry, "PC", coef_rows = 2:3)
  res_la <- run_country(ctry, "LA", coef_rows = 6:7)

  if (!is.null(res_pc)) {
    fig_list1 <- c(fig_list1, list(res_pc$fig))
    df_list1  <- c(df_list1,  list(res_pc$coef_df))
  }
  if (!is.null(res_la)) {
    fig_list2 <- c(fig_list2, list(res_la$fig))
    df_list2  <- c(df_list2,  list(res_la$coef_df))
  }
}


# ── 5. Country annotations ────────────────────────────────────

ncol   <- 7
nrow_n <- 3
titles <- paste0(LETTERS[seq_along(clist1)], ". ", clist1)

annotations_list <- lapply(seq_along(titles), function(i) {
  col_i  <- ((i - 1) %% ncol) + 1
  row_i  <- ceiling(i / ncol)
  x_i    <- ((col_i - 0.5) / ncol) - 0.055
  y_base <- 1 - (row_i - 1) / nrow_n - 0.02
  y_i    <- ifelse(row_i == 1, y_base + 0.02, y_base) - 0.02 / row_i
  list(text    = titles[i],
       x = x_i, y = y_i,
       xref = "paper", yref = "paper",
       xanchor = "left", yanchor = "bottom",
       font = fntlist$noto16, showarrow = FALSE)
})


# ── 6. Combine and export ─────────────────────────────────────
# Layout: P-C and L-A panels interleaved row by row

fig_list_combined <- c(
  fig_list1[1:7],  fig_list2[1:7],
  fig_list1[8:14], fig_list2[8:14],
  fig_list1[15:21],fig_list2[15:21]
)

combined <- plotly::subplot(
  fig_list_combined,
  nrows  = 6,
  shareX = TRUE,
  titleX = TRUE,
  margin = 0.015
) |>
  layout(
    annotations = annotations_list,
    width  = 2000,
    height = 1200,
    margin = list(t = 80, l = 60, r = 30, b = 60)
  )

orca(combined, paste0(outputs, "Fig_Density.svg"))
combined