library(shiny)
library(ggplot2)
library(dplyr)
# Force Shinylive to bundle ggplot2's hidden WebR dependencies
if (FALSE) {
  library(S7)
  library(munsell)
}


n_players <- 8
default_profile <- "Normal"

# Define baseline player profiles in one central list so you can edit them
# or add more entries ("Profile Name" = c(alpha = ..., beta = ...))
player_profiles <- list(
  "Custom" = NULL,
  "Random" = c(alpha = 1.0, beta = 1.0),
  "Normal" = c(alpha = 2.5, beta = 2.5),
  "Good" = c(alpha = 3, beta = 2),
  "Poor" = c(alpha = 2, beta = 3),
  "First or Eighth" = c(alpha = 0.75, beta = 0.75),
  "Setsuko" = c(alpha = 4, beta = 1)
)

default_alpha <- player_profiles[[default_profile]][["alpha"]]
default_beta  <- player_profiles[[default_profile]][["beta"]]

ui <- fluidPage(
  # Custom CSS to tighten vertical spacing and shrink input font/padding
  tags$head(tags$style(HTML("
    .player-block { border-bottom: 1px solid #ddd; padding-bottom: 6px; margin-bottom: 8px; }
    .player-block .form-group { margin-bottom: 2px; }
    .player-block label { font-size: 12px; margin-bottom: 1px; }
    .player-block input[type='number'] { height: 28px; padding: 2px 6px; font-size: 12px; }
    .player-block input[type='text'] { height: 26px; padding: 2px 6px; font-size: 12px; width: 130px; }
    .irs--shiny { height: 32px; }
    .player-header { display: flex; justify-content: space-between; align-items: center; gap: 8px; margin-bottom: 4px; }
    .player-header-left { display: flex; align-items: center; gap: 6px; flex: 1; flex-wrap: wrap; }
    .player-name-input .form-group { margin-bottom: 0; }
    .player-name-input .control-label { display: none; }
    .profile-select .form-group { margin-bottom: 0; }
    .profile-select .control-label { display: none; }
    .profile-select select.form-control { height: 26px; padding: 2px 6px; font-size: 11px; width: 140px; }
    .plot-toggle .form-group { margin-bottom: 0; }
    .plot-toggle .checkbox { margin-top: 0; margin-bottom: 0; min-height: unset; }
    .plot-toggle label { font-size: 12px; font-weight: normal; padding-left: 18px; white-space: nowrap; }
    #toggle_extra_players { margin-top: 6px; width: 100%; }
    #run_sim { margin-bottom: 14px; }
    .placeholder-box { background: #f8f9fa; border-left: 3px solid #6c757d; padding: 10px 14px; margin-bottom: 14px; }
    pre.code-sample { background: #f4f4f4; padding: 10px; border-radius: 4px; font-size: 12px; }
  "))),
  
  titlePanel("Simulating the TFT Vegas Open"),
  
  navlistPanel(
    id = "main_nav",
    widths = c(3, 9),
    
    # ---------------------------------------------------------
    # 1. Choose player profiles
    # ---------------------------------------------------------
    tabPanel(
      title = "1. Choose player profiles",
      h3("Choose Player Profiles"),
      div(
        class = "placeholder-box",
        p(strong("The goal of this dashboard is to generate many simulations of the first round of the TFT Las Vegas Open in order to get a general idea of what the point cutoff is in a particular lobby over the course of four total matches. This dashboard allows the user to control the relative skill levels and play styles of 8 players and visualize the simulated games over 10,000 iterations.")),
        p("Here, I present the baseline profiles I've set up for different classes of TFT players. The X axis for the plots represents a player's skill output for a particular game, and the Y axis for the plots represents what we can consider the concentration of probability that player achieves that skill level. Importantly, Skill does not directly translate into points! See 3. Simulating Scores")),
      fluidRow(
        column(
          width = 6,
          h4("Baseline Profile - Normal"),
          plotOutput("baselinePlot_normal", height = "280px"),
          p(class = "text-muted", "Beta(alpha = 2.5, beta = 2.5) concentrates mass around an average skill level with moderate variance. The probability of good and poor games is equally likely."),
          h4("Baseline Profile — Random"),
          plotOutput("baselinePlot_random", height = "280px"),
          p(class = "text-muted", "Beta(alpha = 1, beta = 1) equally distributed mass across all skill levels. This player is equally likely to play at an extremely poor, moderate, and high levels."),
          h4("Baseline Profile - Good"),
          plotOutput("baselinePlot_good", height = "280px"),
          p(class = "text-muted", " Beta(alpha = 3, beta = 2) concentrates mass above the midpoint with slight variance. Generally above average performance.")
        ),
        column(
          width = 6,
          h4("Baseline Profile - Poor"),
          plotOutput("baselinePlot_poor", height = "280px"),
          p(class = "text-muted", "Beta(alpha = 2, beta = 3) concentrates mass below the midpoint with slight variance. Generally below average performance."),
          h4("Baseline Profile - First or Eighth"),
          plotOutput("baselinePlot_first_eighth", height = "280px"),
          p(class = "text-muted", "Beta(alpha = 0.75, beta = 0.75) shifts probability toward high ceiling and low floor compositions."),
          h4("Baseline Profile - Setsuko"),
          plotOutput("baselinePlot_setsuko", height = "280px"),
          p(class = "text-muted", "Beta(alpha = 4, beta = 1) shifts probability toward high skill output, avoids low skill outputs, and generally playes at quite high levels.")
        )
      )
    ),
    
    # ---------------------------------------------------------
    # 2. Setting your own players
    # ---------------------------------------------------------
    tabPanel(
      title = "2. Setting your own players",
      sidebarLayout(
        sidebarPanel(
          width = 5,
          
          # Players 1-4: visible initially
          lapply(1:4, function(i) {
            div(class = "player-block",
                div(class = "player-header",
                    div(class = "player-header-left",
                        div(class = "player-name-input",
                            textInput(
                              inputId = paste0("name_", i),
                              label = NULL,
                              value = default_profile,
                              placeholder = paste("Player", i)
                            )
                        ),
                        div(class = "profile-select",
                            selectInput(
                              inputId = paste0("profile_", i),
                              label = NULL,
                              choices = names(player_profiles),
                              selected = default_profile
                            )
                        )
                    ),
                    div(class = "plot-toggle",
                        checkboxInput(paste0("show_", i), "Plot PDF", value = TRUE)
                    )
                ),
                
                # Alpha row: Slider (8 cols) + Compact Numeric Box (4 cols)
                fluidRow(
                  column(8, sliderInput(paste0("alpha_", i), "Alpha", min = 0.01, max = 5, value = default_alpha, step = 0.01)),
                  column(4, numericInput(paste0("num_box_alpha_", i), "Exact", min = 0.01, max = 5, value = default_alpha, step = 0.01))
                ),
                
                # Beta row: Slider (8 cols) + Compact Numeric Box (4 cols)
                fluidRow(
                  column(8, sliderInput(paste0("beta_", i), "Beta", min = 0.01, max = 5, value = default_beta, step = 0.01)),
                  column(4, numericInput(paste0("num_box_beta_", i), "Exact", min = 0.01, max = 5, value = default_beta, step = 0.01))
                )
            )
          }),
          
          # Players 5-8: hidden initially until toggled
          conditionalPanel(
            condition = "output.show_extra_players == true",
            lapply(5:n_players, function(i) {
              div(class = "player-block",
                  div(class = "player-header",
                      div(class = "player-header-left",
                          div(class = "player-name-input",
                              textInput(
                                inputId = paste0("name_", i),
                                label = NULL,
                                value = default_profile,
                                placeholder = paste("Player", i)
                              )
                          ),
                          div(class = "profile-select",
                              selectInput(
                                inputId = paste0("profile_", i),
                                label = NULL,
                                choices = names(player_profiles),
                                selected = default_profile
                              )
                          )
                      ),
                      div(class = "plot-toggle",
                          checkboxInput(paste0("show_", i), "Plot PDF", value = FALSE)
                      )
                  ),
                  
                  # Alpha row: Slider (8 cols) + Compact Numeric Box (4 cols)
                  fluidRow(
                    column(8, sliderInput(paste0("alpha_", i), "Alpha", min = 0.01, max = 5, value = default_alpha, step = 0.01)),
                    column(4, numericInput(paste0("num_box_alpha_", i), "Exact", min = 0.01, max = 5, value = default_alpha, step = 0.01))
                  ),
                  
                  # Beta row: Slider (8 cols) + Compact Numeric Box (4 cols)
                  fluidRow(
                    column(8, sliderInput(paste0("beta_", i), "Beta", min = 0.01, max = 5, value = default_beta, step = 0.01)),
                    column(4, numericInput(paste0("num_box_beta_", i), "Exact", min = 0.01, max = 5, value = default_beta, step = 0.01))
                  )
              )
            })
          ),
          
          actionButton("toggle_extra_players", "Show Players 5–8", class = "btn-default btn-sm")
        ),
        
        mainPanel(
          width = 7,
          plotOutput("distPlot", height = "600px"),
          div(
            class = "placeholder-box",
            p("Some general notes for shaping these distributions. The Expected Skill for a given distribution is (8 x alpha) / (alpha + beta). To achieve the U-shape, pick alpha and beta < 1. As a side note, the normal range of the distribution is 0-1, but I scaled it by a factor of 8 to generally relate to TFT placements")
          )
        )
      )
    ),
    
    # ---------------------------------------------------------
    # 3. Simulating scores
    # ---------------------------------------------------------
    tabPanel(
      title = "3. Simulating scores",
      h3("Simulating Scores"),
      div(
        class = "placeholder-box",
        p(strong("Editable simulation notes: "), "The first round of the Vegas open is a series of 4 games, where players place 1-8. Players then receive points based on their placement, with first receiving eight points, second receiving seven, and eighth receiving a single point. After four games, the two players with the top two cumulative scores move to the next round of the Vegas open. Our goal is to find this cutoff for any set of 8 lobby players."),
        p("As noted in 1, the skill output for a given player does not directly translate into points. First, these skill outputs can take decimal places. Next, while obtaining a six for a particular game could be a strong performance, it is possible that a multitude of other players high-rolled and relative to those other performances, a seven may correspond to fewer earned points."),
        p("I simulate the earned points for each player in the simulation as follows: "),
        p("1. For each player, draw a skill output"),
        p("2. Rank each output, and (2.5) for each player, return points for their respective placements"),
        p("3. Repeat four times and calculate the cumulative points for each player. Record the second highest total score."),
        p("Note: This approach does not take into account the human, emotional side of tournament play! Generally, we should not assume the distribution of skill outputs to remain identical game to game for a given player. For example, players ranked outside of the top 2 going into game 4 will most likely shift to an increased variance playstyle to overtake the currently ranked 1 and 2 players.")
      ),
      actionButton("run_sim", "Run Simulation", class = "btn-primary"),
      h4("Simulation Summary Table"),
      tableOutput("simSummaryTable"),
      h4("Simulated Distributions"),
      plotOutput("simPlot", height = "340px"),
      p(class = "text-muted", "Total 4-game points across simulated lobbies per player."),
      plotOutput("topPlot", height = "340px"),
      p(class = "text-muted", "4-game point totals in simulations where the player finished 1st."),
      plotOutput("secondPlot", height = "340px"),
      p(class = "text-muted", "4-game point totals in simulations where the player finished in the top 2.")
    )
  )
)

server <- function(input, output, session) {
  
  get_player_label <- function(i) {
    val <- input[[paste0("name_", i)]]
    if (is.null(val) || !nzchar(trimws(val))) {
      paste("Player", i)
    } else {
      trimws(val)
    }
  }
  
  get_unique_player_labels <- function() {
    raw_labels <- vapply(seq_len(n_players), get_player_label, character(1))
    make.unique(raw_labels, sep = " ")
  }
  
  # --- Page 1: Baseline Beta plots ---
  output$baselinePlot_random <- renderPlot({
    x <- seq(0, 1, 0.01)
    df <- data.frame(
      x = x * 8,
      y = dbeta(x, shape1 = 1, shape2 = 1)
    )
    ggplot(df, aes(x = x, y = y)) +
      geom_line(linewidth = 1, color = "#2b6cb0") +
      theme_bw() +
      labs(x = "Skill", y = "PDF", title = "Baseline A: Beta(1, 1)")
  })
  
  output$baselinePlot_normal <- renderPlot({
    x <- seq(0, 1, 0.01)
    df <- data.frame(
      x = x * 8,
      y = dbeta(x, shape1 = 2.5, shape2 = 2.5)
    )
    ggplot(df, aes(x = x, y = y)) +
      geom_line(linewidth = 1, color = "#2b6cb0") +
      theme_bw() +
      labs(x = "Skill", y = "PDF", title = "Baseline A: Beta(2.5, 2.5)")
  })
  
  output$baselinePlot_good <- renderPlot({
    x <- seq(0, 1, 0.01)
    df <- data.frame(
      x = x * 8,
      y = dbeta(x, shape1 = 3, shape2 = 2)
    )
    ggplot(df, aes(x = x, y = y)) +
      geom_line(linewidth = 1, color = "#2b6cb0") +
      theme_bw() +
      labs(x = "Skill", y = "PDF", title = "Baseline A: Beta(3, 2)")
  })
  
  output$baselinePlot_poor <- renderPlot({
    x <- seq(0, 1, 0.01)
    df <- data.frame(
      x = x * 8,
      y = dbeta(x, shape1 = 2, shape2 = 3)
    )
    ggplot(df, aes(x = x, y = y)) +
      geom_line(linewidth = 1, color = "#2b6cb0") +
      theme_bw() +
      labs(x = "Skill", y = "PDF", title = "Baseline A: Beta(2, 3)")
  })
  
  output$baselinePlot_first_eighth <- renderPlot({
    x <- seq(0, 1, 0.01)
    df <- data.frame(
      x = x * 8,
      y = dbeta(x, shape1 = .75, shape2 = .75)
    )
    ggplot(df, aes(x = x, y = y)) +
      geom_line(linewidth = 1, color = "#2b6cb0") +
      theme_bw() +
      labs(x = "Skill", y = "PDF", title = "Baseline A: Beta(0.75, 0.75)")
  })
  
  output$baselinePlot_setsuko <- renderPlot({
    x <- seq(0, 1, 0.01)
    df <- data.frame(
      x = x * 8,
      y = dbeta(x, shape1 = 4, shape2 = 1)
    )
    ggplot(df, aes(x = x, y = y)) +
      geom_line(linewidth = 1, color = "#2b6cb0") +
      theme_bw() +
      labs(x = "Skill", y = "PDF", title = "Baseline B: Beta(4, 1)")
  })
  
  # --- Page 2: Setting your own players ---
  show_extra <- reactiveVal(FALSE)
  
  observeEvent(input$toggle_extra_players, {
    new_val <- !show_extra()
    show_extra(new_val)
    updateActionButton(
      session,
      "toggle_extra_players",
      label = if (new_val) "Hide Players 5–8" else "Show Players 5–8"
    )
  })
  
  output$show_extra_players <- reactive({
    show_extra()
  })
  outputOptions(output, "show_extra_players", suspendWhenHidden = FALSE)
  
  # Per-player profile dropdowns + synced alpha/beta sliders & numeric boxes
  lapply(1:n_players, function(i) {
    local({
      idx <- i
      auto_managed_name <- reactiveVal(TRUE)
      last_auto_name <- reactiveVal(default_profile)
      applying_profile <- FALSE
      
      name_id  <- paste0("name_", idx)
      prof_id  <- paste0("profile_", idx)
      a_slider <- paste0("alpha_", idx)
      a_box    <- paste0("num_box_alpha_", idx)
      b_slider <- paste0("beta_", idx)
      b_box    <- paste0("num_box_beta_", idx)
      
      # Track whether the user has typed a custom name
      observeEvent(input[[name_id]], {
        current_name <- trimws(input[[name_id]])
        if (!identical(current_name, last_auto_name())) {
          auto_managed_name(FALSE)
        }
      }, ignoreInit = TRUE)
      
      # When a baseline profile is selected, update alpha & beta inputs and (if not customized) player name
      observeEvent(input[[prof_id]], {
        prof_name <- input[[prof_id]]
        vals <- player_profiles[[prof_name]]
        if (!is.null(vals)) {
          applying_profile <<- TRUE
          on.exit({ applying_profile <<- FALSE }, add = TRUE)
          
          a_val <- vals[["alpha"]]
          b_val <- vals[["beta"]]
          updateSliderInput(session, a_slider, value = a_val)
          updateNumericInput(session, a_box, value = a_val)
          updateSliderInput(session, b_slider, value = b_val)
          updateNumericInput(session, b_box, value = b_val)
          
          if (isTRUE(auto_managed_name())) {
            last_auto_name(prof_name)
            updateTextInput(session, name_id, value = prof_name)
          }
        }
      }, ignoreInit = TRUE)
      
      # If the user manually edits alpha or beta away from the active profile, switch dropdown to "Custom"
      observeEvent(list(input[[a_slider]], input[[a_box]], input[[b_slider]], input[[b_box]]), {
        if (isTRUE(applying_profile)) return()
        prof_name <- input[[prof_id]]
        vals <- player_profiles[[prof_name]]
        if (!is.null(vals) && !is.null(input[[a_slider]]) && !is.null(input[[b_slider]])) {
          if (!isTRUE(all.equal(unname(input[[a_slider]]), unname(vals[["alpha"]]), tolerance = 1e-6)) ||
              !isTRUE(all.equal(unname(input[[b_slider]]), unname(vals[["beta"]]), tolerance = 1e-6))) {
            updateSelectInput(session, prof_id, selected = "Custom")
          }
        }
      }, ignoreInit = TRUE)
      
      for (param in c("alpha", "beta")) {
        local({
          p <- param
          slider_id <- paste0(p, "_", idx)
          box_id    <- paste0("num_box_", p, "_", idx)
          syncing   <- FALSE
          
          # Slider -> Numeric Box
          observeEvent(input[[slider_id]], {
            if (isTRUE(syncing)) return()
            s_val <- input[[slider_id]]
            b_val <- input[[box_id]]
            if (!is.null(s_val) && !is.na(s_val) && !is.null(b_val) && !is.na(b_val) &&
                !isTRUE(all.equal(s_val, b_val, tolerance = 1e-6))) {
              syncing <<- TRUE
              on.exit({ syncing <<- FALSE }, add = TRUE)
              updateNumericInput(session, box_id, value = s_val)
            }
          }, ignoreInit = TRUE)
          
          # Numeric Box -> Slider (only sync once a valid in-range number is entered)
          observeEvent(input[[box_id]], {
            if (isTRUE(syncing)) return()
            b_val <- input[[box_id]]
            s_val <- input[[slider_id]]
            if (!is.null(b_val) && !is.na(b_val) && b_val >= 0.01 && b_val <= 5 &&
                !is.null(s_val) && !is.na(s_val) &&
                !isTRUE(all.equal(b_val, s_val, tolerance = 1e-6))) {
              syncing <<- TRUE
              on.exit({ syncing <<- FALSE }, add = TRUE)
              updateSliderInput(session, slider_id, value = b_val)
            }
          }, ignoreInit = TRUE)
        })
      }
    })
  })
  
  output$distPlot <- renderPlot({
    x <- seq(0, 1, 0.01)
    player_labels <- get_unique_player_labels()
    
    # Build combined dataframe for players whose "Plot PDF" toggle is checked
    plot_df <- bind_rows(lapply(1:n_players, function(i) {
      show_p <- input[[paste0("show_", i)]]
      a <- input[[paste0("alpha_", i)]]
      b <- input[[paste0("beta_", i)]]
      req(a, b, !is.na(a), !is.na(b), a > 0, b > 0)
      
      if (!isTRUE(show_p)) {
        return(NULL)
      }
      
      data.frame(
        Player = player_labels[i],
        x = x * 8,
        y = dbeta(x, a, b)
      )
    }))
    
    validate(
      need(nrow(plot_df) > 0, "Select at least one player's 'Plot PDF' toggle to display curves.")
    )
    
    ggplot(plot_df, aes(x = x, y = y, color = Player)) +
      geom_line(linewidth = 1) +
      theme_bw() +
      labs(x = "Skill", y = "PDF", color = NULL)
  })
  
  # --- Page 3: Simulation (recalculates on initial load and when Run Simulation is clicked) ---
  sim_data <- eventReactive(input$run_sim, {
    game_id <- 1:40000
    player_labels <- isolate(get_unique_player_labels())
    
    games_df <- bind_rows(lapply(seq_len(n_players), function(i) {
      a <- isolate(input[[paste0("alpha_", i)]])
      b <- isolate(input[[paste0("beta_", i)]])
      req(a, b, !is.na(a), !is.na(b), a > 0, b > 0)
      data.frame(
        Player = player_labels[i],
        game_id = game_id,
        skill_output = rbeta(length(game_id), a, b) * 8
      )
    }))
    
    point_df <- games_df %>%
      group_by(game_id) %>%
      mutate(
        point = rank(skill_output, ties.method = "random"),
        game_num = ((game_id - 1) %% 4) + 1,
        sim_num = ((game_id - 1) %/% 4) + 1
      ) %>%
      ungroup()
    
    total_point_df <- point_df %>%
      group_by(Player, sim_num) %>%
      summarize(total_points = sum(point), .groups = "drop") %>%
      group_by(sim_num) %>%
      mutate(sim_rank = rank(-total_points, ties.method = "random")) %>%
      ungroup()
    
    sim_counts <- total_point_df %>%
      count(Player, total_points, name = "n")
    
    top_counts <- total_point_df %>%
      filter(sim_rank == 1) %>%
      count(Player, total_points, name = "n")
    
    top_two_counts <- total_point_df %>%
      filter(sim_rank <= 2) %>%
      count(Player, total_points, name = "n")
    
    second_scores <- total_point_df %>%
      filter(sim_rank == 2)
    
    avg_top2_cutoff <- mean(second_scores$total_points)
    
    summary_table <- total_point_df %>%
      group_by(Player) %>%
      summarize(
        `Top 1 Finishes` = sum(sim_rank == 1),
        `Top 2 Finishes` = sum(sim_rank <= 2),
        `Avg Points Needed for Top 2` = round(avg_top2_cutoff, 2),
        .groups = "drop"
      ) %>%
      arrange(factor(Player, levels = player_labels))
    
    list(
      sim_counts = sim_counts,
      top_counts = top_counts,
      top_two_counts = top_two_counts,
      summary_table = summary_table
    )
  }, ignoreNULL = FALSE)
  
  output$simSummaryTable <- renderTable({
    sim_data()$summary_table
  }, striped = TRUE, bordered = TRUE, spacing = "s")
  
  output$simPlot <- renderPlot({
    df <- sim_data()$sim_counts
    ggplot(df, aes(x = total_points, y = n, fill = Player)) +
      geom_col(color = "white") +
      theme_bw() +
      labs(
        x = "Total Points, 4 games",
        y = "Count",
        fill = "Player",
        title = "Total Points per Player"
      ) +
      facet_wrap(~Player)
  })
  
  output$topPlot <- renderPlot({
    df <- sim_data()$top_counts
    ggplot(df, aes(x = total_points, y = n)) +
      geom_col(color = "white") +
      theme_bw() +
      labs(
        x = "Total Points, 4 games",
        y = "Count",
        title = "Total Top 1 Finishes per Player"
      ) +
      facet_wrap(~Player)
  })
  
  output$secondPlot <- renderPlot({
    df <- sim_data()$top_two_counts
    ggplot(df, aes(x = total_points, y = n)) +
      geom_col(color = "white") +
      theme_bw() +
      labs(
        x = "Total Points, 4 games",
        y = "Count",
        title = "Total Top 2 Finishes per Player"
      ) +
      facet_wrap(~Player)
  })
}

shinyApp(ui = ui, server = server)