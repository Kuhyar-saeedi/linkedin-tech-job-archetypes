# =====================================================================
# Tech job-ad archetypes - Shiny dashboard
# SMBDM course project (Tor Vergata) - all analysis done in R
# Run:  shiny::runApp("app")        (data in app/data, created by R/07_prepare_app_data.R)
# =====================================================================
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(dplyr); library(ggplot2)
  library(plotly); library(visNetwork); library(DT)
})

rd <- function(f) read.csv(file.path("data", f), stringsAsFactors = FALSE, check.names = FALSE)
arch  <- rd("archetypes.csv");  pts   <- rd("points.csv");    lift <- rd("skill_lift.csv")
nodes <- rd("network_nodes.csv"); edges <- rd("network_edges.csv")
eff   <- rd("salary_effects.csv"); orr  <- rd("odds_ratios.csv"); cmp <- rd("model_comparison.csv")
ovl   <- rd("fuzzy_overlap_pairs.csv"); ari <- rd("method_ari.csv"); sel <- rd("cluster_selection.csv")
msens <- rd("fuzzy_m_sensitivity.csv"); crisp <- rd("fuzzy_crispness.csv"); nsens <- rd("network_sensitivity.csv")

nice <- function(x) gsub("_", " ", x)
arch <- arch[order(arch$cluster), ]
arch_names <- arch$name
pal <- setNames(c("#4E79A7", "#F28E2B", "#59A14F", "#E15759", "#B07AA1", "#76B7B2",
                  "#EDC948", "#9C755F", "#BAB0AC")[seq_along(arch_names)], arch_names)
kfmt <- function(x) ifelse(is.na(x), "n/a", paste0("$", format(round(x / 1000), big.mark = ","), "k"))
sil_all <- sum(arch$silhouette * arch$n) / sum(arch$n)
skill_choices <- nodes$skill[order(-nodes$prevalence)]
names(skill_choices) <- nice(skill_choices)

ui <- page_navbar(
  title = "Tech job-ad archetypes",
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  # ---------------------------------------------------------------- Overview
  nav_panel("Overview",
    layout_columns(col_widths = c(3, 3, 3, 3),
      value_box("Job postings analysed", format(nrow(pts), big.mark = ","), theme = "primary"),
      value_box("Role archetypes", nrow(arch), theme = "info"),
      value_box("Mean silhouette", sprintf("%.3f", sil_all), "soft structure, not sharp classes", theme = "warning"),
      value_box("'Hybrid' postings", sprintf("%.0f%%", 100 * mean(pts$max_u < 0.5)),
                "highest fuzzy membership < 0.5", theme = "secondary")),
    card(card_header("What is this?"),
      p("LinkedIn tech job postings (Kaggle: LinkedIn Job Postings 2023-2024) are clustered by the ",
        strong("text of the ad"), " (TF-IDF, LSA, spherical k-means), then described by the ",
        strong("skills"), " they ask for. A skill co-occurrence network shows how skills travel together,",
        " regression models relate role and skills to seniority and advertised pay, and fuzzy c-means",
        " shows that many postings are hybrids of several archetypes."),
      p("Explore: ", strong("Archetypes"), " (what is each family?), ", strong("Skill network"),
        " (which skills bridge families?), ", strong("Pay & seniority"), ", ",
        strong("Find my profile"), " (which archetype do your skills point to?), and ",
        strong("Methods"), " (including what did not work).")),
    card(card_header("Read with care"),
      tags$ul(
        tags$li("Only postings with at least 2 core technical skills are kept; skills come from a keyword dictionary, so they are recall-limited."),
        tags$li("Silhouette is ~0.06 (her scale: <= 0.25 = no strong structure). Archetypes are overlapping role families, not hard classes."),
        tags$li("Salary is shown in only ~30% of postings, so pay results describe those postings only."),
        tags$li("All regression results are associations in advertised postings, not causal effects."))),
    card(card_header("Author"), p("Kuhyar Saeedi - Tor Vergata University - Statistical Methods for Big Data Management."))),

  # ------------------------------------------------------------- Archetypes
  nav_panel("Archetypes",
    layout_sidebar(
      sidebar = sidebar(width = 280,
        selectInput("arch", "Archetype", choices = setNames(arch_names, nice(arch_names)), selected = "ml_data_science"),
        uiOutput("stats"),
        hr(), strong("Closest neighbours (fuzzy overlap)"), tableOutput("nb")),
      layout_columns(col_widths = c(7, 5),
        card(card_header("Postings in text space (LSA dims 1-2)"), plotlyOutput("map", height = 430)),
        card(card_header("Skills over-represented vs all postings (lift)"), plotOutput("skillbar", height = 430))),
      card(card_header("Top terms of the archetype"), textOutput("terms")))),

  # ------------------------------------------------------------ Skill network
  nav_panel("Skill network",
    layout_sidebar(
      sidebar = sidebar(width = 280,
        sliderInput("jmin", "Minimum Jaccard (edge strength)", 0.10, 0.40, 0.10, step = 0.01),
        selectInput("comm", "Community", c("All", sort(unique(nodes$community)))),
        p("Edges link skills that co-occur in at least 30 postings with lift > 1. Node size = share of postings.
           Colours = Louvain communities. Click a node to highlight its neighbours.")),
      card(card_header("Skill co-occurrence network"), visNetworkOutput("net", height = 560)),
      card(card_header("Centrality (degree = partners; betweenness = bridge between areas)"), DTOutput("cent")))),

  # ----------------------------------------------------------- Pay & seniority
  nav_panel("Pay & seniority",
    layout_columns(col_widths = c(6, 6),
      card(card_header("Salary difference by archetype (%)"), plotOutput("pay", height = 360),
           p(class = "text-muted", "Linear model on log salary; reference = software generalist; controls: seniority, remote, contract type, years of experience stated, degree. Robust (HC3) 95% CI.")),
      card(card_header("Odds of a senior posting by archetype"), plotOutput("odds", height = 360),
           p(class = "text-muted", "Logistic regression; reference = software generalist; odds ratio > 1 = more likely senior (log scale)."))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Do skills add predictive power beyond the archetype? (10-fold CV, LASSO)"), plotOutput("cmpplot", height = 330)),
      card(card_header("Other covariates in the salary model"), DTOutput("effother")))),

  # ---------------------------------------------------------- Find my profile
  nav_panel("Find my profile",
    layout_sidebar(
      sidebar = sidebar(width = 320,
        selectizeInput("skills", "Skills you have / want", choices = skill_choices, multiple = TRUE,
                       selected = c("python", "sql", "machine_learning"),
                       options = list(placeholder = "type a skill...")),
        p(class = "text-muted", "Naive-Bayes style score from the share of each archetype's postings that mention each skill (unselected skills ignored). A heuristic for exploration, not a validated classifier.")),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Which archetype do these skills point to?"), plotOutput("post", height = 360)),
        card(card_header("Reading"), uiOutput("reading"))))),

  # ------------------------------------------------------------------ Methods
  nav_panel("Methods",
    layout_columns(col_widths = c(6, 6),
      card(card_header("Choosing k: silhouette and within-cluster SS"), plotOutput("selplot", height = 300),
           p(class = "text-muted", "The curve is flat (about 0.05-0.08): the silhouette cannot choose k. k = 9 was fixed by interpretability and stability (mean bootstrap ARI 0.76 over 30 resamples).")),
      card(card_header("Do different methods find the same groups? (ARI)"), tableOutput("ari"),
           p(class = "text-muted", "Same data and K. Ward is the least consistent; the Ward dendrogram also had a low cophenetic correlation (0.34), so k-means is the main solution."))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Fuzzy c-means: fuzzifier m (10 dimensions, c = 9)"), tableOutput("msens"),
           p(class = "text-muted", "At m = 2 (and already at 1.5 in the full 50-d space) memberships collapse to 1/c: the algorithm returns the trivial solution. m = 1.4 is the fuzziest value that keeps structure.")),
      card(card_header("Crispness of archetypes (fuzzy)"), tableOutput("crisp"))),
    card(card_header("What did not work (and what it changed)"),
      tags$ol(
        tags$li("Clustering the 0/1 skill flags with Jaccard distance: silhouette ~0.04. Postings average ~2 skills, distances are mostly ties -> cluster the text instead and use skills to describe clusters."),
        tags$li("A recruiter's pasted intro sentence formed its own 'cluster' with the highest silhouette (0.39) but the lowest stability (Jaccard 0.23): high silhouette is not meaningful structure. Boilerplate removed."),
        tags$li("Project managers and office staff entered through generic skills (Excel, reporting): those skills no longer count towards the technical-skill filter."),
        tags$li("Fuzzy c-means on the full 50-dimensional space collapsed to memberships of exactly 1/9 (distance concentration). Fixed with 10 dimensions and a small fuzzifier."),
        tags$li("Salary: raw values contain impossible numbers; only 25k-600k USD is kept and the model is on log salary."))))
)

server <- function(input, output, session) {

  # ---- Archetypes
  a <- reactive(arch[arch$name == input$arch, ])
  output$stats <- renderUI({
    r <- a()
    tags$table(class = "table table-sm",
      tags$tr(tags$td("Postings"), tags$td(format(r$n, big.mark = ","), sprintf(" (%.1f%%)", r$pct))),
      tags$tr(tags$td("Senior share"), tags$td(sprintf("%.0f%%", 100 * r$senior_share))),
      tags$tr(tags$td("Remote share"), tags$td(sprintf("%.0f%%", 100 * r$remote_share))),
      tags$tr(tags$td("Median salary"), tags$td(kfmt(r$median_salary), sprintf(" (n=%d)", r$n_salary))),
      tags$tr(tags$td("Stability (Jaccard)"), tags$td(sprintf("%.2f", r$jaccard_stability))),
      tags$tr(tags$td("Silhouette"), tags$td(sprintf("%.3f", r$silhouette))))
  })
  output$nb <- renderTable({
    o <- ovl %>% filter(a == input$arch | b == input$arch) %>%
      mutate(neighbour = nice(ifelse(a == input$arch, b, a))) %>% arrange(desc(overlap)) %>% head(3)
    o[, c("neighbour", "overlap")]
  })
  output$map <- renderPlotly({
    s <- pts[pts$archetype == input$arch, ]
    plot_ly() %>%
      add_trace(data = pts, x = ~dim1, y = ~dim2, type = "scattergl", mode = "markers",
                marker = list(size = 3, color = "#CCCCCC", opacity = 0.5), hoverinfo = "skip", showlegend = FALSE) %>%
      add_trace(data = s, x = ~dim1, y = ~dim2, type = "scattergl", mode = "markers",
                marker = list(size = 5, color = unname(pal[input$arch]), opacity = 0.8),
                text = ~paste0(title, "<br>2nd: ", nice(second), " (max membership ", max_u, ")"),
                hoverinfo = "text", name = nice(input$arch)) %>%
      layout(xaxis = list(title = "LSA dim 1", zeroline = FALSE), yaxis = list(title = "LSA dim 2", zeroline = FALSE),
             legend = list(orientation = "h"))
  })
  output$skillbar <- renderPlot({
    l <- lift %>% filter(archetype == input$arch, share_in >= 0.10) %>% arrange(desc(lift)) %>% head(10)
    ggplot(l, aes(reorder(nice(skill), lift), lift)) +
      geom_col(fill = pal[[input$arch]]) + geom_hline(yintercept = 1, linetype = 2) + coord_flip() +
      labs(x = NULL, y = "lift = share in archetype / share overall (skills in >= 10% of the archetype)") +
      theme_minimal(base_size = 13)
  })
  output$terms <- renderText({ paste(strsplit(a()$top_terms, ", ")[[1]], collapse = "  |  ") })

  # ---- Network
  output$net <- renderVisNetwork({
    e <- edges %>% filter(weight >= input$jmin)
    nd <- nodes
    if (input$comm != "All") { nd <- nd %>% filter(community == as.numeric(input$comm))
                               e <- e %>% filter(from %in% nd$skill, to %in% nd$skill) }
    nd <- nd %>% filter(skill %in% c(e$from, e$to))
    validate(need(nrow(nd) > 0, "No edges at this threshold: lower the minimum Jaccard."))
    vn <- data.frame(id = nd$skill, label = nice(nd$skill), group = as.character(nd$community),
                     value = nd$prevalence * 100,
                     title = sprintf("<b>%s</b><br>group: %s<br>share of postings: %.1f%%<br>degree: %d, betweenness: %.3f",
                                     nice(nd$skill), nd$group, 100 * nd$prevalence, nd$degree, nd$betweenness))
    ve <- data.frame(from = e$from, to = e$to, value = e$weight * 10,
                     title = sprintf("Jaccard %.2f, %d postings, lift %.1f", e$weight, e$n, e$lift))
    visNetwork(vn, ve) %>%
      visOptions(highlightNearest = list(enabled = TRUE, degree = 1), nodesIdSelection = FALSE) %>%
      visPhysics(solver = "forceAtlas2Based", stabilization = list(iterations = 200)) %>%
      visLayout(randomSeed = 1)
  })
  output$cent <- renderDT({
    datatable(nodes %>% transmute(skill = nice(skill), group, community, prevalence = round(prevalence, 3),
                                  degree, betweenness = round(betweenness, 3), eigenvector = round(eigen, 3)),
              rownames = FALSE, options = list(pageLength = 8, order = list(list(4, "desc"))))
  })

  # ---- Pay & seniority
  output$pay <- renderPlot({
    e <- eff %>% filter(grepl("^archetype", term)) %>% mutate(term = nice(sub("^archetype", "", term)))
    ggplot(e, aes(reorder(term, pct), pct, ymin = lo, ymax = hi)) +
      geom_pointrange(color = "#2C3E50") + geom_hline(yintercept = 0, linetype = 2) + coord_flip() +
      labs(x = NULL, y = "% salary difference vs software generalist") + theme_minimal(base_size = 13)
  })
  output$odds <- renderPlot({
    e <- orr %>% filter(grepl("^archetype", term)) %>% mutate(term = nice(sub("^archetype", "", term)))
    ggplot(e, aes(reorder(term, OR), OR, ymin = lo, ymax = hi)) +
      geom_pointrange(color = "#2C3E50") + geom_hline(yintercept = 1, linetype = 2) + coord_flip() +
      scale_y_log10() + labs(x = NULL, y = "odds ratio of a senior posting (log scale)") + theme_minimal(base_size = 13)
  })
  output$cmpplot <- renderPlot({
    d <- cmp; d$spec <- factor(d$spec, levels = unique(d$spec))
    ggplot(d, aes(spec, score)) + geom_col(fill = "#4E79A7") + geom_text(aes(label = score), vjust = -0.3) +
      facet_wrap(~ target, scales = "free_y") + labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 12) + theme(axis.text.x = element_text(angle = 25, hjust = 1))
  })
  output$effother <- renderDT({
    e <- eff %>% filter(!grepl("^archetype", term)) %>%
      transmute(term = nice(term), `% effect` = round(pct, 1), `CI low` = round(lo, 1), `CI high` = round(hi, 1), p = signif(p, 2))
    datatable(e, rownames = FALSE, options = list(pageLength = 8, dom = "tp"))
  })

  # ---- Find my profile
  post <- reactive({
    sk <- input$skills; req(length(sk) > 0)
    sc <- sapply(arch$name, function(an) {
      l <- lift[lift$archetype == an, ]
      log(arch$n[arch$name == an] / sum(arch$n)) + sum(log(l$share_in[match(sk, l$skill)] + 0.01))
    })
    p <- exp(sc - max(sc)); p / sum(p)
  })
  output$post <- renderPlot({
    p <- post(); d <- data.frame(archetype = nice(names(p)), p = as.numeric(p), raw = names(p))
    ggplot(d, aes(reorder(archetype, p), p, fill = raw)) + geom_col(show.legend = FALSE) +
      scale_fill_manual(values = pal) + coord_flip() + scale_y_continuous(labels = scales::percent) +
      labs(x = NULL, y = "score share") + theme_minimal(base_size = 13)
  })
  output$reading <- renderUI({
    p <- post(); top <- names(which.max(p)); r <- arch[arch$name == top, ]
    more <- lift %>% filter(archetype == top, !(skill %in% input$skills), share_in >= 0.15) %>%
      arrange(desc(lift)) %>% head(6)
    tagList(
      p(strong(nice(top)), sprintf(" is the closest archetype (%.0f%% of the score).", 100 * max(p))),
      p(sprintf("In this archetype: median advertised salary %s (n=%d with salary), %.0f%% senior postings, %.0f%% remote.",
                kfmt(r$median_salary), r$n_salary, 100 * r$senior_share, 100 * r$remote_share)),
      p("Skills frequently asked in this archetype that you did not select: ",
        strong(paste(nice(more$skill), collapse = ", ")), "."),
      p(class = "text-muted", "Associations in advertised postings; not a prediction of your pay or job."))
  })

  # ---- Methods
  output$selplot <- renderPlot({
    ggplot(sel, aes(k, silhouette)) + geom_line() + geom_point() + geom_vline(xintercept = 9, linetype = 2) +
      scale_x_continuous(breaks = sel$k) + labs(x = "number of clusters k", y = "mean silhouette") +
      theme_minimal(base_size = 13)
  })
  output$ari <- renderTable(ari, digits = 3)
  output$msens <- renderTable(msens, digits = 3)
  output$crisp <- renderTable({ crisp$archetype <- nice(crisp$archetype); crisp }, digits = 3)
}

shinyApp(ui, server)
