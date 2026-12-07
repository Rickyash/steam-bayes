# app.R - "Should you trust 100% positive?"

library(shiny)
library(bslib)
library(ggplot2)

# Link shown in the navigation bar
GITHUB_URL <- "https://github.com/Rickyash/steam-bayes"


# ==== Part 1: data and prior =================================================
games <- read.csv("data/steam_reviews.csv", stringsAsFactors = FALSE,
                  encoding = "UTF-8")
games$rate <- games$positive / games$n          # raw like-rate k / n

PRIOR <- fit_prior(games$positive, games$n)      # about Beta(3.9, 1.5)
PRIOR_MEAN <- PRIOR[["a"]] / sum(PRIOR)          # about 72%
PRIOR_STRENGTH <- sum(PRIOR)                     # about 5 "imaginary reviews"

pct <- function(x) sprintf("%.1f%%", 100 * x)
# "1 review" / "2,345 reviews"
reviews <- function(n) paste(formatC(n, big.mark = ",", format = "d"),
                             ifelse(n == 1, "review", "reviews"))
BLUE <- "#257de0"; ORANGE <- "#f47230"; GREEN <- "#00b894"
COLORS <- c("#257de0", "#f47230", "#00b894", "#f2a600",
            "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
theme_set(theme_minimal(base_size = 14) +
            theme(legend.position = "top", panel.grid.minor = element_blank()))


# ==== Part 2: page layout ===================================================
ui <- page_navbar(
  title = "Should you trust 100% positive?",
  theme = bs_theme(version = 5, primary = "#2a475e"),
  fillable = FALSE,
  header = tagList(
    withMathJax(),
    tags$script(HTML("$(document).on('shown.bs.tab', function () {
      if (window.MathJax && MathJax.Hub) MathJax.Hub.Queue(['Typeset', MathJax.Hub]);
    });"))
  ),

  # ---- Tab 0: overview and data ----
  nav_panel("Overview",
    includeHTML("text/overview.html"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Figure 1. Like-rate vs. Number of Reviews"),
           plotOutput("ov_funnel", height = "340px")),
      card(card_header("Table 1. Top 10 Games: Raw Like-rate vs. Bayesian Lower Bound"),
           tableOutput("ov_table"))
    ),
    includeHTML("text/findings.html")
  ),

  # ---- Tab 1: Bayesian ranking ----
  nav_panel("1 · Bayesian ranking",
    layout_sidebar(
      sidebar = sidebar(
        sliderInput("rk_strength", "Prior strength (imaginary reviews, a + b)",
                    min = 1, max = 200, value = round(PRIOR_STRENGTH)),
        sliderInput("rk_min", "Only games with at least this many reviews",
                    min = 1, max = 500, value = 1),
        radioButtons("rk_by", "Rank by",
                     c("Raw like-rate k / n" = "raw",
                       "Posterior mean" = "mean",
                       "Lower end of 90% interval" = "lower"),
                     selected = "lower")
      ),
      uiOutput("rk_text"),
      card(card_header("Shrinkage: each dot is a game"),
           plotOutput("rk_plot", height = "380px")),
      card(card_header("Top 20"), tableOutput("rk_table"))
    )
  ),

  # ---- Tab 2: Bayesian updating, review by review ----
  nav_panel("2 · Bayesian updating",
    layout_sidebar(
      sidebar = sidebar(
        selectizeInput("st_game", "Game", choices = NULL),
        sliderInput("st_t", "Reviews seen so far", min = 0, max = 300,
                    value = 10, step = 1,
                    animate = animationOptions(interval = 250)),
        p(class = "small text-muted",
          "Press ▶ to feed reviews one by one.")
      ),
      uiOutput("st_text"),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Belief now (blue) vs. prior (grey)"),
             plotOutput("st_density", height = "320px")),
        card(card_header("Estimate as reviews arrive (band = 90% interval)"),
             plotOutput("st_path", height = "320px"))
      )
    )
  ),

  # ---- Tab 3: decision making (Thompson sampling) ----
  nav_panel("3 · Decision making",
    layout_sidebar(
      sidebar = sidebar(
        sliderInput("bd_k", "Number of games", min = 2, max = 8, value = 5),
        sliderInput("bd_rounds", "Rounds", min = 100, max = 3000,
                    value = 1000, step = 100),
        numericInput("bd_seed", "Random seed (which games)", value = 3),
        actionButton("bd_go", "Run simulation", class = "btn-primary")
      ),
      card(card_header("The games (the model does not know these rates)"),
           tableOutput("bd_table")),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Regret: likes lost vs. always showing the best game (10 runs)"),
             plotOutput("bd_regret", height = "340px")),
        card(card_header("Thompson sampling: what it believes at round t"),
             sliderInput("bd_t", "Round t", min = 1, max = 1000, value = 20,
                         width = "100%", animate = animationOptions(interval = 300)),
             plotOutput("bd_post", height = "260px"))
      )
    )
  ),

  # ---- Tab 4: method and math ----
  nav_panel("Method & math", includeHTML("text/method.html")),

  nav_spacer(),
  nav_item(tags$a("Code on GitHub", href = GITHUB_URL, target = "_blank"))
)


# ==== Part 3: computation and plots ==========================================
server <- function(input, output, session) {

  # ---------- Overview (fixed settings, no controls) ----------
  output$ov_funnel <- renderPlot({
    ggplot(games, aes(n, rate)) +
      geom_point(alpha = 0.15, size = 1, color = BLUE) +
      scale_x_log10(labels = scales::comma) +
      scale_y_continuous(labels = scales::percent) +
      labs(x = "Number of reviews (log scale)", y = "Like-rate k / n")
  })

  output$ov_table <- renderTable({
    d <- cbind(games, posterior(games$positive, games$n, PRIOR[["a"]], PRIOR[["b"]]))
    raw   <- head(d[order(-d$rate, d$name), ], 10)   # by raw like-rate
    bayes <- head(d[order(-d$lo), ], 10)             # by lower end of 90% interval
    data.frame(`#` = 1:10,
               `By raw rate` = sprintf("%s (%s)", raw$name, reviews(raw$n)),
               `By Bayesian lower bound` = sprintf("%s (%s)", bayes$name, reviews(bayes$n)),
               check.names = FALSE)
  }, striped = TRUE, spacing = "s")

  # ---------- 1. Bayesian ranking ----------
  # Prior mean is fixed at the fitted 72%; the user only changes its strength
  rk_prior <- reactive({
    s <- input$rk_strength
    c(a = PRIOR_MEAN * s, b = (1 - PRIOR_MEAN) * s)
  })

  rk_data <- reactive({
    d <- games[games$n >= input$rk_min, ]
    p <- rk_prior()
    d <- cbind(d, posterior(d$positive, d$n, p[["a"]], p[["b"]]))
    score <- switch(input$rk_by, raw = d$rate, mean = d$post_mean, lower = d$lo)
    d[order(-score, d$name), ]
  })

  output$rk_text <- renderUI({
    p <- rk_prior()
    p(sprintf("Prior: Beta(%.1f, %.1f). Prior mean %s. %s games ranked.",
              p[["a"]], p[["b"]], pct(PRIOR_MEAN),
              format(nrow(rk_data()), big.mark = ",")))
  })

  output$rk_plot <- renderPlot({
    ggplot(rk_data(), aes(rate, post_mean, color = log10(n))) +
      geom_abline(linetype = "dashed", color = "grey50") +
      geom_hline(yintercept = PRIOR_MEAN, linetype = "dotted", color = ORANGE) +
      geom_point(alpha = 0.4, size = 1.2) +
      scale_color_gradient(low = "#c9ddf5", high = "#0b3d7a",
                           name = "log10(reviews)") +
      scale_x_continuous(labels = scales::percent) +
      scale_y_continuous(labels = scales::percent) +
      labs(x = "Raw like-rate k / n", y = "Posterior mean",
           caption = "Dashed: no change. Dotted orange: prior mean. Pale dots (few reviews) move most.")
  })

  output$rk_table <- renderTable({
    d <- head(rk_data(), 20)
    data.frame(Rank = 1:nrow(d), Game = d$name,
               Reviews = format(d$n, big.mark = ","),
               `Raw rate` = pct(d$rate), `Posterior mean` = pct(d$post_mean),
               `90% interval` = paste(pct(d$lo), "–", pct(d$hi)),
               check.names = FALSE)
  }, striped = TRUE, spacing = "s")

  # ---------- 2. Bayesian updating ----------
  # 27,000 games: server = TRUE sends names only as the user types
  updateSelectizeInput(session, "st_game", server = TRUE,
                       choices = games$name[order(-games$n)],
                       selected = "Artifact")

  st_game <- reactive({
    req(input$st_game)
    games[games$name == input$st_game, ][1, ]
  })

  st_path <- reactive({
    g <- st_game()
    replay_reviews(g$positive, g$n, PRIOR[["a"]], PRIOR[["b"]])
  })

  # When the game changes, set the slider maximum to its review count (at most 300)
  observeEvent(st_game(), {
    m <- min(st_game()$n, 300)
    updateSliderInput(session, "st_t", max = m, value = min(input$st_t, m))
  })

  st_now <- reactive({                     # posterior at the current step
    path <- st_path()
    path[min(input$st_t, nrow(path) - 1) + 1, ]
  })

  output$st_text <- renderUI({
    g <- st_game(); s <- st_now()
    div(class = "alert alert-secondary",
      h5(sprintf("After %d review%s of %s:", s$t, ifelse(s$t == 1, "", "s"), g$name)),
      sprintf("P(next review is positive) = %s. 90%% interval: %s – %s. ",
              pct(s$mean), pct(s$lo), pct(s$hi)),
      sprintf("All %s together say %s.", reviews(g$n), pct(g$rate)))
  })

  output$st_density <- renderPlot({
    s <- st_now(); g <- st_game()
    x <- seq(0.001, 0.999, length.out = 400)
    curves <- rbind(
      data.frame(x = x, y = dbeta(x, PRIOR[["a"]], PRIOR[["b"]]), which = "Prior"),
      data.frame(x = x, y = dbeta(x, s$a, s$b), which = "Now"))
    ggplot(curves, aes(x, y, color = which, linetype = which)) +
      geom_line(linewidth = 1) +
      geom_vline(xintercept = g$rate, linetype = "dotted", color = ORANGE) +
      scale_color_manual(values = c(Prior = "grey50", Now = BLUE), name = NULL) +
      scale_linetype_manual(values = c(Prior = "dashed", Now = "solid"), name = NULL) +
      scale_x_continuous(labels = scales::percent) +
      labs(x = "Like-rate θ", y = "Density",
           caption = "Dotted orange: rate from all reviews")
  })

  output$st_path <- renderPlot({
    path <- st_path(); g <- st_game()
    shown <- path[path$t <= st_now()$t, ]
    ggplot(shown, aes(t)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), fill = BLUE, alpha = 0.15) +
      geom_line(aes(y = mean, color = "Bayes (posterior mean)"), linewidth = 1) +
      geom_point(data = tail(shown, 1), aes(y = mean), color = BLUE, size = 2.5) +
      geom_line(aes(y = raw, color = "Raw rate so far"), linewidth = 1, na.rm = TRUE) +
      geom_hline(yintercept = g$rate, linetype = "dotted", color = "grey40") +
      scale_color_manual(values = c("Bayes (posterior mean)" = BLUE,
                                    "Raw rate so far" = ORANGE), name = NULL) +
      scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
      xlim(0, max(path$t)) +
      labs(x = "Reviews seen", y = "Estimated like-rate")
  })

  # ---------- 3. Decision making ----------
  # Re-pick games and re-simulate only on button click (ignoreNULL = FALSE: also run once at start)
  bd_games <- eventReactive(input$bd_go, {
    validate(need(is.numeric(input$bd_seed) && !is.na(input$bd_seed),
                  "Enter a number as the random seed."))
    pool <- games[games$n >= 500, ]            # many reviews -> reliable true like-rate
    set.seed(input$bd_seed)
    picked <- pool[sample(nrow(pool), input$bd_k), ]
    picked[order(-picked$rate), ]
  }, ignoreNULL = FALSE)

  bd_sim <- eventReactive(input$bd_go, {
    p <- bd_games()$rate
    rounds <- input$bd_rounds
    withProgress(message = "Simulating...", {
      # Average 10 runs per strategy so one lucky run does not decide the result
      avg <- sapply(c(ts = "ts", greedy = "greedy", random = "random"), function(s)
        rowMeans(sapply(1:10, function(i) run_bandit(p, rounds, s, seed = i)$regret)))
      list(avg = avg, ts = run_bandit(p, rounds, "ts", seed = 1))
    })
  }, ignoreNULL = FALSE)

  # After a new simulation, set the 'Round t' slider maximum to the new number of rounds
  observeEvent(bd_sim(), {
    updateSliderInput(session, "bd_t", max = nrow(bd_sim()$ts$A),
                      value = min(input$bd_t, nrow(bd_sim()$ts$A)))
  })

  output$bd_table <- renderTable({
    g <- bd_games(); ts <- bd_sim()$ts
    data.frame(Game = g$name, `True like-rate` = pct(g$rate),
               `Times shown by Thompson sampling (run 1)` = tabulate(ts$choice, nrow(g)),
               check.names = FALSE)
  }, striped = TRUE, spacing = "s")

  output$bd_regret <- renderPlot({
    avg <- bd_sim()$avg
    d <- data.frame(round = rep(1:nrow(avg), 3),
                    regret = c(avg),
                    strategy = factor(rep(c("Thompson sampling", "Greedy", "Random"),
                                          each = nrow(avg)),
                                      levels = c("Thompson sampling", "Greedy", "Random")))
    ggplot(d, aes(round, regret, color = strategy)) +
      geom_line(linewidth = 1) +
      scale_color_manual(values = c("Thompson sampling" = BLUE,
                                    "Greedy" = ORANGE, "Random" = GREEN), name = NULL) +
      labs(x = "Round", y = "Cumulative regret")
  })

  output$bd_post <- renderPlot({
    g <- bd_games(); ts <- bd_sim()$ts
    t <- min(input$bd_t, nrow(ts$A))
    x <- seq(max(0.001, min(g$rate) - 0.15), 0.999, length.out = 400)  # start below the worst game
    curves <- do.call(rbind, lapply(seq_len(nrow(g)), function(k)
      data.frame(x = x, y = dbeta(x, ts$A[t, k], ts$B[t, k]), game = g$name[k])))
    curves$game <- factor(curves$game, levels = g$name)
    ggplot(curves, aes(x, y, color = game)) +
      geom_line(linewidth = 1) +
      geom_vline(data = data.frame(rate = g$rate, game = factor(g$name, levels = g$name)),
                 aes(xintercept = rate, color = game), linetype = "dotted") +
      scale_color_manual(values = COLORS, name = NULL) +
      scale_x_continuous(labels = scales::percent) +
      labs(x = "Like-rate θ (dotted = true rate)", y = "Density") +
      theme(legend.position = "right")
  })
}

shinyApp(ui, server)
