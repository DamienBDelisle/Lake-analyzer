
setwd("C:/Users/BOIDA4/OneDrive - QC380/Documents/ZELS/Quota_ZELS_2026")

# ============================================================
# app.R — Lake Analyszer
# ============================================================
library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(plotly)
library(scales)
library(Kendall)   # Mann-Kendall
require(rsconnect)
# ── Données ───────────────────────────────────────────────────────────────────
zels <- read.csv2("zels_all_data.csv", header = TRUE, fileEncoding = "latin1")
zels <- zels %>%
  mutate(
    lac       = factor(lac),
    Annee     = as.integer(Annee),
    masse_tot = as.numeric(masse_tot),
    masse_moy = as.numeric(masse_moy),
    succes    = as.numeric(succes),
    capture   = as.numeric(capture),
    Effort    = as.numeric(Effort)
  )

annee_min_global <- min(zels$Annee, na.rm = TRUE)
annee_max_global <- max(zels$Annee, na.rm = TRUE)

# ── Thème ggplot ──────────────────────────────────────────────────────────────
theme_dashboard <- theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    panel.grid.minor = element_blank(),
    axis.text        = element_text(size = 10),
    axis.title       = element_text(size = 11),
    axis.text.x      = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

scale_annee <- scale_x_continuous(
  breaks = function(x) seq(floor(min(x)), ceiling(max(x)), by = 2),
  labels = function(x) as.integer(x)
)
scale_y_marge <- scale_y_continuous(expand = expansion(mult = c(0.15, 0.15)))

# ── Helpers statistiques ──────────────────────────────────────────────────────

# Pente de Sen (médiane des pentes entre toutes les paires)
sen_slope <- function(x, y) {
  ok <- complete.cases(x, y)
  x  <- x[ok]; y <- y[ok]
  n  <- length(x)
  if (n < 3) return(NA_real_)
  slopes <- numeric(0)
  for (i in 1:(n-1))
    for (j in (i+1):n)
      if (x[j] != x[i]) slopes <- c(slopes, (y[j] - y[i]) / (x[j] - x[i]))
  median(slopes, na.rm = TRUE)
}

# Mann-Kendall p-value
mk_pval <- function(y) {
  ok <- !is.na(y)
  if (sum(ok) < 4) return(NA_real_)
  tryCatch(MannKendall(y[ok])$sl[1], error = function(e) NA_real_)
}

# Variation relative début→fin (moyenne premier tiers vs dernier tiers)
pct_change <- function(x, y) {
  ok <- complete.cases(x, y)
  x  <- x[ok]; y <- y[ok]
  n  <- length(x)
  if (n < 4) return(NA_real_)
  t1 <- y[1:max(1, floor(n/3))]
  t2 <- y[min(n, n - floor(n/3) + 1):n]
  m1 <- mean(t1, na.rm = TRUE)
  m2 <- mean(t2, na.rm = TRUE)
  if (is.na(m1) || m1 == 0) return(NA_real_)
  (m2 - m1) / m1 * 100
}

# Résumé complet d'une variable
var_summary <- function(annees, vals, label) {
  ok  <- complete.cases(annees, vals)
  a   <- annees[ok]; v <- vals[ok]
  n   <- length(v)
  moy <- if (n > 0) round(mean(v), 2) else NA_real_
  et  <- if (n > 1) round(sd(v),   2) else NA_real_
  sl  <- if (n > 2) round(sen_slope(a, v), 3) else NA_real_
  pv  <- mk_pval(v)
  pc  <- pct_change(a, v)
  
  tendance <- if (is.na(pv) || is.na(sl)) "—" else {
    sig  <- pv < 0.05
    dir  <- if (sl > 0) "↑" else if (sl < 0) "↓" else "→"
    if (sig) paste0("<b>", dir, " sig.</b>") else paste0(dir, " n.s.")
  }
  pct_txt <- if (is.na(pc)) "—" else sprintf("%+.1f%%", pc)
  
  data.frame(
    Variable  = label,
    Moyenne   = moy,
    `Éc.-type` = et,
    `Pente/an (Sen)` = if (is.na(sl)) "—" else as.character(sl),
    `p (M-K)`  = if (is.na(pv)) "—" else sprintf("%.3f", pv),
    Tendance  = tendance,
    `Δ période` = pct_txt,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# ── Fonction centrale : série temporelle plotly ────────────────────────────────
# Construit un graphique plotly avec :
#   - série principale (ligne + points)
#   - ligne moyenne horizontale (toggle)
#   - droite de tendance OLS (toggle)
#   - lignes de quota facultatives
make_ts_plot <- function(d, y_col, color, y_lab,
                         quota_old = NA, quota_new = NA,
                         y_min_zero = FALSE) {
  ok  <- complete.cases(d$Annee, d[[y_col]])
  d   <- d[ok, ] %>% arrange(Annee)
  if (nrow(d) < 2) return(plotly_empty())
  
  y   <- d[[y_col]]
  moy <- mean(y, na.rm = TRUE)
  
  # OLS trend
  fit   <- lm(y ~ d$Annee)
  y_hat <- fitted(fit)
  
  p <- plot_ly()
  
  # ── Série principale ──────────────────────────────────────────────────────
  p <- p %>% add_trace(
    data      = d,
    x         = ~Annee, y = ~.data[[y_col]],
    type      = "scatter", mode = "lines+markers",
    line      = list(color = color, width = 2),
    marker    = list(color = color, size = 7,
                     line = list(color = "white", width = 0.8)),
    text      = ~paste0("<b>", Annee, "</b><br>", y_lab, " : ",
                        round(.data[[y_col]], 2)),
    hoverinfo = "text",
    name      = y_lab,
    legendgroup = "main", showlegend = TRUE
  )
  
  # ── Moyenne horizontale ───────────────────────────────────────────────────
#  p <- p %>% add_trace(
#    x         = range(d$Annee),
#    y         = c(moy, moy),
#    type      = "scatter", mode = "lines",
#   line      = list(color = color, width = 1.8, dash = "dot"),
#    hoverinfo = "text",
#    text      = paste0("Moyenne : ", round(moy, 2)),
#    name      = paste0("Moyenne (", round(moy, 2), ")"),
#    legendgroup = "mean", showlegend = TRUE,
#    visible   = TRUE
#  )
  
  # ── Tendance Theil–Sen ────────────────────────────────────────────────
  sen <- sen_slope(d$Annee, y)
  
  if (!is.na(sen)) {
    
    # intercept robuste (médiane des résidus)
    intercept <- median(y - sen * d$Annee, na.rm = TRUE)
    
    y_sen <- intercept + sen * d$Annee
    
    sen_col <- if (sen >= 0) "#16a085" else "#c0392b"
    
    p <- p %>% add_trace(
      x         = d$Annee,
      y         = y_sen,
      type      = "scatter", mode = "lines",
      line      = list(color = sen_col, width = 2.5, dash = "dot"),
      hoverinfo = "skip",
      name      = sprintf("Theil-Sen (pente=%.3f)", sen),
      legendgroup = "sen",
      showlegend = TRUE,
      visible   = TRUE
    )
  }
  
  
  
  
  # ── Tendance OLS ──────────────────────────────────────────────────────────
  slope <- coef(fit)[2]
  pv    <- summary(fit)$coefficients[2, 4]
  trend_col <- if (slope >= 0) "#2ecc71" else "#e74c3c"
  trend_lbl <- sprintf("Tendance OLS (pente=%.3f, p=%.3f)", slope, pv)
  
  p <- p %>% add_trace(
    x         = d$Annee,
    y         = y_hat,
    type      = "scatter", mode = "lines",
    line      = list(color = trend_col, width = 2, dash = "dashdot"),
    hoverinfo = "skip",
    name      = trend_lbl,
    legendgroup = "trend", showlegend = TRUE,
    visible   = TRUE
  )
  
  # ── Quotas ────────────────────────────────────────────────────────────────
  if (!is.na(quota_old))
    p <- p %>% add_trace(
      x = range(d$Annee), y = c(quota_old, quota_old),
      type = "scatter", mode = "lines",
      line = list(color = "red", width = 1.5, dash = "dash"),
      hoverinfo = "text", text = paste0("Ancien quota : ", quota_old),
      name = paste0("Ancien quota (", quota_old, ")"),
      showlegend = TRUE, visible = TRUE
    )
  
  if (!is.na(quota_new))
    p <- p %>% add_trace(
      x = range(d$Annee), y = c(quota_new, quota_new),
      type = "scatter", mode = "lines",
      line = list(color = "#27ae60", width = 1.5, dash = "dash"),
      hoverinfo = "text", text = paste0("Nouveau quota : ", quota_new),
      name = paste0("Nouveau quota (", quota_new, ")"),
      showlegend = TRUE, visible = TRUE
    )
  
  y_range <- if (y_min_zero)
    list(rangemode = "tozero")
  else
    list(autorange = TRUE)
  
  p %>% layout(
    xaxis  = list(title = "Année", zeroline = FALSE, tickformat = "d",
                  dtick = 2),
    yaxis  = c(list(title = y_lab, zeroline = FALSE), y_range),
    legend = list(orientation = "h", x = 0, y = -0.28,
                  bgcolor = "rgba(255,255,255,0.8)", font = list(size = 10)),
    margin = list(t = 10, r = 10, b = 90, l = 55),
    hovermode = "closest"
  )
}

# ── Corrélation plotly ─────────────────────────────────────────────────────────
stats_corr <- function(x, y) {
  ok <- complete.cases(x, y); x <- x[ok]; y <- y[ok]
  if (length(x) < 3) return(list(r2=NA, r=NA, n=length(x)))
  list(r2=summary(lm(y~x))$r.squared, r=cor(x,y,method="pearson"), n=length(x))
}

make_corr_plot <- function(df, x_col, y_col, x_lab, y_lab) {
  ok <- complete.cases(df[[x_col]], df[[y_col]])
  df <- df[ok, ] %>% arrange(Annee)
  if (nrow(df) < 3) return(plotly_empty(type="scatter", mode="markers"))
  st    <- stats_corr(df[[x_col]], df[[y_col]])
  fit   <- lm(df[[y_col]] ~ df[[x_col]])
  x_seq <- seq(min(df[[x_col]]), max(df[[x_col]]), length.out=150)
  y_hat <- coef(fit)[1] + coef(fit)[2] * x_seq
  annot <- sprintf("<b>R² = %.3f</b><br>r = %.3f<br>n = %d", st$r2, st$r, st$n)
  plot_ly() %>%
    add_trace(data=df, x=~.data[[x_col]], y=~.data[[y_col]],
              type="scatter", mode="markers",
              marker=list(size=10, color=~Annee,
                          colorscale=list(c(0,"#b3cde3"),c(1,"#08306b")),
                          colorbar=list(title="Année", tickformat="d", len=0.6),
                          line=list(color="white", width=0.8)),
              text=~paste0("<b>Année : ", Annee, "</b><br>",
                           x_lab," : ",round(.data[[x_col]],3),"<br>",
                           y_lab," : ",round(.data[[y_col]],3)),
              hoverinfo="text", showlegend=FALSE) %>%
    add_trace(x=x_seq, y=y_hat, type="scatter", mode="lines",
              line=list(color="#e74c3c", width=2),
              hoverinfo="skip", name="Régression", showlegend=TRUE) %>%
    layout(xaxis=list(title=x_lab, zeroline=FALSE),
           yaxis=list(title=y_lab, zeroline=FALSE),
           legend=list(x=0.01,y=0.99,bgcolor="rgba(255,255,255,0.8)"),
           annotations=list(list(
             text=annot, x=1, y=0, xref="paper", yref="paper",
             xanchor="right", yanchor="bottom", showarrow=FALSE,
             font=list(size=13), bgcolor="rgba(255,255,255,0.85)",
             bordercolor="#aaa", borderwidth=1, borderpad=6)),
           margin=list(t=10,r=20,b=60,l=60))
}

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_sidebar(
  title = tags$h2("Lake Analyzer par Damien Boivin-Delisle"),
  theme = bs_theme(preset = "yeti"),
  
  tags$head(tags$style(HTML("
    .year-box { width: 72px !important; display:inline-block; }
    .year-row  { display:flex; align-items:center; gap:6px; margin-bottom:4px; }
    .sidebar-stats-table { width:100%; font-size:0.72rem;
                           border-collapse:collapse; margin-top:0.25rem; }
    .sidebar-stats-table th { background:#e9ecef; text-align:center;
                               padding:3px 5px; border:1px solid #dee2e6;
                               font-weight:600; font-size:0.70rem; }
    .sidebar-stats-table td { padding:2px 5px; border:1px solid #dee2e6;
                               text-align:right; }
    .sidebar-stats-table td:first-child { text-align:left; font-weight:500; }
    .sidebar-stats-table tr:nth-child(even) { background:#f8f9fa; }
  "))),
  
  sidebar = sidebar(
    width = 290,
    
    selectInput("lac", "Choisir un lac :",
                choices  = sort(unique(zels$lac)),
                selected = levels(zels$lac)[1]),
    
    # ── Slider + boîtes années synchronisées ─────────────────────────────────
    tags$label("Plage d'années", class="form-label"),
    div(class="year-row",
        numericInput("annee_debut", NULL, value = annee_max_global - 10,
                     min = annee_min_global, max = annee_max_global,
                     step = 1, width = "80px"),
        tags$span("→"),
        numericInput("annee_fin", NULL, value = annee_max_global,
                     min = annee_min_global, max = annee_max_global,
                     step = 1, width = "80px")
    ),
    sliderInput("annees", NULL,
                min   = annee_min_global, max = annee_max_global,
                value = c(annee_max_global - 10, annee_max_global),
                step  = 1, sep = "", width = "100%"),
    
    hr(),
    
    # ── Tableau statistiques + tendance ──────────────────────────────────────
    tags$small(tags$strong("Statistiques & tendances")),
    tags$br(),
    htmlOutput("table_stats"),
    
    hr(),
    
    tags$strong("Quotas (onglet 1)"),
    tags$br(), tags$br(),
    numericInput("quota_old", "Ancien quota (Nb) :", value = NA, min = 0),
    numericInput("quota_new", "Nouveau quota (Nb) :", value = NA, min = 0)
  ),
  
  navset_card_underline(
    
    # ── Onglet 1 : Séries temporelles ──────────────────────────────────────
    nav_panel(
      "Séries temporelles",
      layout_columns(
        col_widths  = c(6, 6),
        row_heights = "420px",
        card(card_header("Captures par année"),
             card_body(padding="0.25rem",
                       plotlyOutput("plot_catch", height="360px"))),
        card(card_header("Succès"),
             card_body(padding="0.25rem",
                       plotlyOutput("plot_succes", height="360px"))),
        card(card_header("Effort"),
             card_body(padding="0.25rem",
                       plotlyOutput("plot_effort", height="360px"))),
        card(card_header("Masse moyenne par poisson"),
             card_body(padding="0.25rem",
                       plotlyOutput("plot_masse_moy", height="360px")))
      )
    ),
    
    # ── Onglet 2 : Corrélation ──────────────────────────────────────────────
    nav_panel(
      "Effort vs Captures",
      layout_columns(
        col_widths  = c(6, 6),
        row_heights = "500px",
        card(full_screen=TRUE,
             card_header("Données brutes",
                         tooltip(bsicons::bs_icon("info-circle"),
                                 "Relation linéaire effort–captures.")),
             card_body(padding="0.25rem",
                       plotlyOutput("plot_corr_brut", height="440px"))),
        card(full_screen=TRUE,
             card_header("Données normalisées (z-score)",
                         tooltip(bsicons::bs_icon("info-circle"),
                                 "Variables centrées-réduites.")),
             card_body(padding="0.25rem",
                       plotlyOutput("plot_corr_norm", height="440px")))
      ),
      layout_columns(
        col_widths=12,
        card(card_header("Interprétation automatique"),
             card_body(uiOutput("interpretation")))
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # ── Synchronisation slider ↔ boîtes ──────────────────────────────────────
  observeEvent(input$annees, {
    if (!isTRUE(all.equal(input$annee_debut, input$annees[1])))
      updateNumericInput(session, "annee_debut", value = input$annees[1])
    if (!isTRUE(all.equal(input$annee_fin, input$annees[2])))
      updateNumericInput(session, "annee_fin",   value = input$annees[2])
  }, ignoreInit = TRUE)
  
  observeEvent(c(input$annee_debut, input$annee_fin), {
    d <- input$annee_debut; f <- input$annee_fin
    if (is.na(d) || is.na(f)) return()
    d <- max(annee_min_global, min(d, annee_max_global))
    f <- max(annee_min_global, min(f, annee_max_global))
    if (d > f) { tmp <- d; d <- f; f <- tmp }
    if (!isTRUE(all.equal(input$annees, c(d, f))))
      updateSliderInput(session, "annees", value = c(d, f))
  }, ignoreInit = TRUE)
  
  # ── Données filtrées ──────────────────────────────────────────────────────
  data_filtre <- reactive({
    zels %>% filter(lac == input$lac,
                    Annee >= input$annees[1],
                    Annee <= input$annees[2])
  })
  
  data_norm <- reactive({
    d <- data_filtre() %>% filter(!is.na(Effort), !is.na(capture))
    d %>% mutate(Effort_z  = as.numeric(scale(Effort)),
                 capture_z = as.numeric(scale(capture)))
  })
  
  # ── Tableau sidebar ───────────────────────────────────────────────────────
  output$table_stats <- renderUI({
    d <- data_filtre()
    
    rows <- bind_rows(
      var_summary(d$Annee, d$capture,   "Captures"),
      var_summary(d$Annee, d$succes,    "Succès"),
      var_summary(d$Annee, d$Effort,    "Effort"),
      var_summary(d$Annee, d$masse_moy, "Masse moy. (g)")
    )
    
    # Construire le HTML du tableau manuellement pour supporter le HTML dans les cellules
    header <- paste0(
      "<table class='sidebar-stats-table'>",
      "<thead><tr>",
      "<th>Variable</th><th>Moy.</th><th>Éc.-t.</th>",
      "<th>Sen/an</th><th>p M-K</th><th>Dir.</th><th>Δ%</th>",
      "</tr></thead><tbody>"
    )
    
    body <- paste(apply(rows, 1, function(r) {
      paste0("<tr>",
             "<td>", r["Variable"], "</td>",
             "<td>", r["Moyenne"], "</td>",
             "<td>", r["Éc.-type"], "</td>",
             "<td>", r["Pente/an (Sen)"], "</td>",
             "<td>", r["p (M-K)"], "</td>",
             "<td>", r["Tendance"], "</td>",
             "<td>", r["Δ période"], "</td>",
             "</tr>")
    }), collapse="")
    
    footer <- "</tbody></table>"
    HTML(paste0(header, body, footer))
  })
  
  # ── Onglet 1 : graphiques ─────────────────────────────────────────────────
  output$plot_catch <- renderPlotly({
    make_ts_plot(data_filtre(), "capture", "#1f77b4", "Captures",
                 quota_old  = input$quota_old,
                 quota_new  = input$quota_new,
                 y_min_zero = TRUE)
  })
  
  output$plot_succes <- renderPlotly({
    make_ts_plot(data_filtre(), "succes", "#2ca02c", "Succès")
  })
  
  output$plot_effort <- renderPlotly({
    make_ts_plot(data_filtre(), "Effort", "#ff7f0e", "Effort")
  })
  
  output$plot_masse_moy <- renderPlotly({
    make_ts_plot(data_filtre(), "masse_moy", "#8c564b", "Masse moy. (g)")
  })
  
  # ── Onglet 2 ──────────────────────────────────────────────────────────────
  output$plot_corr_brut <- renderPlotly({
    make_corr_plot(data_filtre(), "Effort", "capture", "Effort", "Captures")
  })
  
  output$plot_corr_norm <- renderPlotly({
    make_corr_plot(data_norm(), "Effort_z", "capture_z",
                   "Effort (z-score)", "Captures (z-score)")
  })
  
  output$interpretation <- renderUI({
    d  <- data_filtre() %>% filter(!is.na(Effort), !is.na(capture))
    if (nrow(d) < 3) return(tags$p("Pas assez de données."))
    st <- stats_corr(d$Effort, d$capture)
    r2 <- st$r2; r <- st$r
    if (is.na(r2)) {
      couleur <- "secondary"; msg <- "Corrélation incalculable."
    } else if (r2 >= 0.7 && r > 0) {
      couleur <- "success"
      msg <- sprintf("R² = %.3f — Forte corrélation positive (r = %.3f) : captures proportionnelles à l'effort. Aucun signe de surexploitation.", r2, r)
    } else if (r2 >= 0.4 && r > 0) {
      couleur <- "warning"
      msg <- sprintf("R² = %.3f — Corrélation modérée (r = %.3f) : relation partiellement linéaire. À surveiller.", r2, r)
    } else if (r <= 0) {
      couleur <- "danger"
      msg <- sprintf("R² = %.3f, r = %.3f — Corrélation négative/nulle : signal fort de surexploitation.", r2, r)
    } else {
      couleur <- "danger"
      msg <- sprintf("R² = %.3f — Faible corrélation (r = %.3f) : décrochage apparent.", r2, r)
    }
    div(class=paste0("alert alert-", couleur), style="margin-bottom:0;",
        tags$strong(sprintf("Lac %s  |  %d–%d  |  n = %d années",
                            input$lac, input$annees[1], input$annees[2], nrow(d))),
        tags$br(), msg)
  })
}

# ============================================================
shinyApp(ui = ui, server = server)
