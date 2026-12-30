#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Web application to run ELO system
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# top ----

library(shiny)
library(tidyverse)
library(magrittr)
library(DT)
library(ggthemes)
library(shinycssloaders)
library(quarto)

data_base <- readRDS("data/processed/race_data_final.rds")
source("code/compute_team_rating.R")
source("code/compute_driver_elo_change_in_race.R")
source("code/compute_drivers_elo.R")
source("code/compute_season_weights.R")

# reference season length for season weights: average number of races per
# season in the full data, so weights do not depend on the selected range
n_ref_season <- mean(compute_season_weights(data_base)$n_races)

# color palette
palette_11 <- c(
  "#1b9e77",  # Teal green
  "#d95f02",  # Orange
  "#7570b3",  # Purple
  "#e7298a",  # Pink
  "#66a61e",  # Olive green
  "#e6ab02",  # Mustard yellow
  "#a6761d",  # Brown
  "#666666",  # Dark grey
  "#1f78b4",  # Blue
  "#b2df8a",  # Light green
  "#fb9a99"   # Light red
)

#quarto::quarto_render("www/info.qmd", output_format = "html")
#_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _



# USER INTERFACE ----------------------------------------------------------
#__________________________________________________________________________

ui <- fluidPage(

  tags$head(tags$script(HTML("
    // Sets the height of the 'About' iframe to the height of its content and
    // updates it whenever the content changes size (e.g. when the formulas
    // have rendered or the tab is shown), so the iframe never scrolls itself
    function resizeInfoFrame(frame) {
      var doc = frame.contentDocument;
      if (!doc) return;
      var setHeight = function() {
        var h = doc.body.getBoundingClientRect().height;
        if (h > 0) frame.style.height = Math.ceil(h) + 40 + 'px';
      };
      setHeight();
      if (window.ResizeObserver) new ResizeObserver(setHeight).observe(doc.body);
    }
    // Fixed table headers float above the page, so they would also show up
    // in other tabs: when the tab changes, enable them only for visible tables
    $(document).on('shown.bs.tab', function() {
      if (!($.fn.dataTable && $.fn.dataTable.FixedHeader)) return;
      $.each($.fn.dataTable.tables(), function(i, table) {
        var dt = $(table).DataTable();
        if (dt.fixedHeader) {
          dt.fixedHeader.enable($(table).is(':visible'));
          dt.fixedHeader.adjust();
        }
      });
    });
  "))),

  titlePanel("F1 Driver ELO System"),
  
  sidebarLayout(
    sidebarPanel(
      width = 2, 
      sliderInput("season_range", 
                  label = "Select Season Range", 
                  min = 1950, 
                  max = 2026,  # Adjust this based on available data
                  value = c(1950, 2026),  # Default range
                  step = 1,  # Steps of 1 year
                  sep = ""),
      numericInput("elo_start", "Initial ELO Value", value = 1000, min = 500, max = 2000),
      numericInput("elo_pot", "ELO Pot", value = 10, min = 1, max = 100),
      numericInput("z", "z (ELO weight)", value = 500, min = 100, max = 2000),
      numericInput("r", "r (Inter-team comparison)", value = 3, min = 1, max = 10),
      checkboxInput("avg_change", "Average ELO change across duels", value = FALSE),
      sliderInput("season_alpha", "Season length correction (α)",
                  min = 0, max = 1, value = 0, step = 0.1),
      actionButton("run", "Run ELO System")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Final Rankings",
                 fluidRow(
                   column(3,
                          numericInput("min_races", "Minimum Number of Races",
                                       value = 1, min = 1, step = 1)
                          )
                   ),
                 fluidRow(
                   column(6,
                          h3("Final ELO Ranking"),
                          withSpinner(DTOutput("elo_table"))
                          ),  # First table
                   column(6,
                          h3("Peak ELO Ranking"),
                          withSpinner(DTOutput("elo_peak_table"))
                          )  # Second table
                   )
                 ),
        tabPanel("Race Details",
                 fluidRow(
                   column(3,
                          selectInput("detail_season", "Select Season", choices = NULL),
                          selectInput("detail_round", "Select Round", choices = NULL),
                          selectInput("detail_driver", "Select Driver", choices = NULL),
                          actionButton("generate_detail", "Generate Table")
                   ),
                   column(9,
                          h3("Driver Performance in Selected Race"),
                          uiOutput("race_detail_summary"),
                          withSpinner(DTOutput("race_detail_table"))
                          )
                   )
                 ),
        tabPanel("Driver Comparison Over Time",
                 fluidRow(
                   column(3,
                          sliderInput("plot_season_range",
                                      label = "Select Season Range",
                                      min = 1950,
                                      max = 2024,
                                      value = c(2000, 2024),
                                      step = 1,
                                      sep = "")
                   ),
                   column(9,
                          selectizeInput("plot_drivers",
                                         label = "Select up to 11 Drivers",
                                         choices = NULL,  # will be updated
                                         multiple = TRUE,
                                         options = list(maxItems = 11))
                   )
                 ),
                 fluidRow(
                   column(12, withSpinner(plotOutput("elo_plot",
                                                     height = "550px")))
                 )
        ),
        tabPanel("Driver Comparison Over Career",
                 fluidRow(
                   column(9,
                          selectizeInput("plot_drivers_career",
                                         label = "Select up to 11 Drivers",
                                         choices = NULL,  # will be updated
                                         multiple = TRUE,
                                         options = list(maxItems = 11))
                   )
                 ),
                 fluidRow(
                   column(12, withSpinner(plotOutput("elo_plot_career",
                                                     height = "550px")))
                 )
        ),
        tabPanel("About the ELO System",
                 fluidRow(
                   column(12,
                          # height adapts to the content (see script in
                          # the page head), so only the page scrolls
                          tags$iframe(
                            src = "info.html",  # Shiny looks in /www/ automatically
                            width = "100%",
                            scrolling = "no",
                            style = "border: none; overflow: hidden;",
                            onload = "resizeInfoFrame(this)"
                          )
                   )
                 )
        )
      )
    )
  )
)


# SERVER ------------------------------------------------------------------
#__________________________________________________________________________


server <- function(input, output, session) {
  

  # 1. Run ELO system -------------------------------------------------------
  #__________________________________________________________________________
  
  elo_results <- eventReactive(input$run, {
    
    filtered_data <-
      data_base %>%
      filter(year >= input$season_range[1] & year <= input$season_range[2])
    
    # parameters of this run, stored with the results so that the race
    # details and plots stay consistent even if the inputs change afterwards
    params <- list(elo_start = input$elo_start,
                   elo_pot = input$elo_pot,
                   z = input$z,
                   r = input$r,
                   avg_change = input$avg_change,
                   season_alpha = input$season_alpha)

    results <- compute_drivers_elo(
      data = filtered_data,
      race_ID = "raceId",
      driver_ID = "driverRef",
      constructor_ID = "constructorRef",
      elo_start_value = params$elo_start,
      elo_pot = params$elo_pot,
      z = params$z,
      r = params$r,
      avg_elo_change_of_duels = params$avg_change,
      season_weight_alpha = params$season_alpha,
      n_ref = n_ref_season
    )

    c(results, list(params = params))

  })
  #_________________________________________________________________
  #_________________________________________________________________
  
  # 2. Ranking tables -------------------------------------------------------
  #__________________________________________________________________________
  
  # number of races each driver has entered (counting races, not entries, so
  # drivers who shared cars in the same race are only counted once)
  drivers_n_races <- reactive({

    req(elo_results())

    elo_results()$race_data %>%
      distinct(driverRef, raceId) %>%
      count(driverRef, name = "n_races")

  })

  # minimum number of races for the ranking tables (empty input = no filter)
  min_races <- reactive({

    if (is.na(input$min_races)) 1 else input$min_races

  })

  drivers_elo <- reactive({

    req(elo_results())  # ensures it's available before proceeding

    elo_results()$drivers_final_elo %>%
    left_join(drivers_n_races(), by = "driverRef") %>%
    left_join(elo_results()$race_data %>%
                distinct(driverRef, .keep_all = TRUE) %>%
                mutate(name = paste0(forename, " ", surname)) %>%
                select(driverRef, name),
              by = "driverRef") %>%
    filter(n_races >= min_races()) %>%
    arrange(-elo) %>%
    mutate(rank = row_number(),
           elo = round(elo)) %>%
    select(Rank = rank, Driver = name, ELO = elo, Races = n_races)

  })
  #_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ 
  
  drivers_peak_elo <- reactive({
    
    req(elo_results())  # ensures it's available before proceeding
    
    elo_results()$race_data %>% 
      group_by(driverRef) %>% 
      # number races, not rows: drivers who shared cars appear twice per race
      mutate(race_number = match(raceId, unique(raceId)),
             Driver = paste0(forename, " ", surname)) %>%
      filter(elo == max(elo)) %>%
      filter(race_number == max(race_number)) %>%
      slice(1) %>%  # one row per driver if cars were shared in that race
      ungroup() %>%
      left_join(drivers_n_races(), by = "driverRef") %>%
      filter(n_races >= min_races()) %>%
      arrange(-elo) %>%
      # round only after finding the peak, so near-equal ratings don't tie
      mutate(rank = row_number(),
             elo = round(elo)) %>%
      select(Rank = rank, Driver, ELO = elo, `In Race` = race_number)

  })
  #_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
  
  output$elo_table <- renderDT({
    
    # full-length table (page scrolls, not the table); the header stays
    # visible at the top of the window while scrolling
    datatable(drivers_elo(),
              rownames = FALSE,
              extensions = "FixedHeader",
              options = list(bPaginate = FALSE,
                             info = FALSE,
                             fixedHeader = TRUE))
  })
  
  output$elo_peak_table <- renderDT({
    
    datatable(drivers_peak_elo(),
              rownames = FALSE,
              extensions = "FixedHeader",
              options = list(bPaginate = FALSE,
                             info = FALSE,
                             fixedHeader = TRUE))
  })
  #__________________________________________________________________
  #__________________________________________________________________
  
  # 3. Race-specific table --------------------------------------------------
  #__________________________________________________________________________
  
  # Populate season options once elo_results is available
  observeEvent(elo_results(), {
    race_data <- elo_results()$race_data
    
    updateSelectInput(session, "detail_season", 
                      choices = sort(unique(race_data$year)))

  })
  
  # Update round options based on selected season
  observeEvent(input$detail_season, {
    req(elo_results(), input$detail_season)
    race_data <- elo_results()$race_data
    
    rounds <- 
      race_data %>%
      filter(year == input$detail_season) %>%
      pull(round) %>%
      unique() %>%
      sort()
    
    updateSelectInput(session, "detail_round", choices = rounds)
  })
  
  # Update driver options based on selected race
  observeEvent({input$detail_season
                input$detail_round
                }, {
    
    req(elo_results(), input$detail_season, input$detail_round)
    
    race_data <- elo_results()$race_data
    
    drivers <- 
      race_data %>%
      filter(year == input$detail_season &
             round == input$detail_round &
             !is.na(position)) %>% 
      mutate(name = paste(forename, surname)) %>%
      distinct(driverRef, name) %>%
      arrange(name)
    
    updateSelectInput(session, "detail_driver",
                      choices = setNames(drivers$driverRef, drivers$name))
    
  })
  
  # Compute the duels of the selected driver in the selected race
  race_detail <- eventReactive(input$generate_detail, {
    req(elo_results(), input$detail_season, input$detail_round,
        input$detail_driver)

    params <- elo_results()$params

      selected_race_data <-
        elo_results()$race_data %>%
        filter(year == input$detail_season,
               round == input$detail_round,
               !is.na(position)
               ) %>%
        # drivers who shared cars: keep best position, as in the computation
        arrange(position) %>%
        distinct(driverRef, .keep_all = TRUE)
      
      # create race 0 with starting elo for computations in first race
      elo_base <- 
        elo_results()$race_data %>% 
        distinct(driverRef, .keep_all = TRUE) %>% 
        mutate(raceId = 0,
               elo = params$elo_start)
      
      selected_elo_data <-
        elo_results()$race_data %>%
        bind_rows(elo_base) %>%
        filter(raceId < unique(selected_race_data$raceId)) %>% 
        filter(driverRef %in% selected_race_data$driverRef) %>% 
        group_by(driverRef) %>%
        filter(raceId == max(raceId)) %>%
        slice(1) %>%  # drivers who shared cars appear twice per race
        ungroup()

      drivers_elo_change <- 
        compute_driver_elo_change_in_race(
          driver = input$detail_driver,
          race_data = selected_race_data,
          elo_data = selected_elo_data,
          z = params$z,
          r = params$r,
          elo_pot = params$elo_pot,
          season_weight =
            elo_results()$season_weights %>%
            filter(year == input$detail_season) %>%
            pull(season_weight)
        )

      # names of drivers in the race
      race_names <-
        selected_race_data %>%
        distinct(driverRef, .keep_all = TRUE) %>%
        mutate(name = paste0(forename, " ", surname)) %>%
        select(driverRef, name)

      # driver's elo after the race (as used in the rankings)
      elo_after <-
        selected_race_data$elo[selected_race_data$driverRef ==
                                 input$detail_driver][1]

      list(
        duels = drivers_elo_change %>%
          left_join(race_names, by = c("opponent" = "driverRef")),
        driver_name = race_names$name[race_names$driverRef ==
                                        input$detail_driver],
        elo_after = elo_after
      )

  })

  # Summary line with the values that are the same for every duel
  output$race_detail_summary <- renderUI({

    detail <- race_detail()
    duels <- detail$duels

    elo_before <- duels$driver_elo[1]
    elo_change <- detail$elo_after - elo_before

    p(
      strong(detail$driver_name),
      sprintf(" · Position %d · Team rating %.3f · Season weight %.2f",
              duels$driver_position[1], duels$driver_team_rating[1],
              duels$season_weight[1]),
      br(),
      sprintf("Elo %.0f → %.0f (%+.2f)",
              elo_before, detail$elo_after, elo_change)
    )

  })

  # One row per opponent, ordered by finishing position
  output$race_detail_table <- renderDT({

    duels <-
      race_detail()$duels %>%
      arrange(opponent_position) %>%
      mutate(across(c(opponent_elo), ~ round(.x)),
             across(c(opponent_team_rating), ~ round(.x, 3)),
             across(c(driver_elo_input, opponent_elo_input, driver_elo_delta),
                    ~ round(.x, 2))) %>%
      select(name, opponent_position, opponent_team_rating, opponent_elo,
             driver_elo_input, opponent_elo_input, driver_elo_delta)

    datatable(duels,
              rownames = FALSE,
              class = "compact stripe hover",
              options = list(bPaginate = FALSE,
                             searching = FALSE,
                             info = FALSE),
              escape = FALSE,
              colnames = c("Opponent", "Pos.", "Team<br>Rating", "Elo",
                           "Driver<br>Stake", "Opponent<br>Stake",
                           "Elo<br>Change"))
  })
  #____________________________________________________________________
  #____________________________________________________________________
  
  # 4. ELO over time --------------------------------------------------------
  #__________________________________________________________________________
  
  # Keep plot season range in sync with global one
  observeEvent(input$season_range, {
    updateSliderInput(session, "plot_season_range",
                      min = input$season_range[1],
                      max = input$season_range[2],
                      value = input$season_range)
  })
  
  # Fixed colors for the plotted drivers: a driver keeps their color as long
  # as they stay selected; a newly added driver gets the first free color, and
  # the color of a removed driver becomes free again
  persistent_colors <- function(selected) {
    assigned <- character(0)  # named vector: driverRef -> color
    reactive({
      sel <- selected()
      assigned <<- assigned[names(assigned) %in% sel]
      for (d in setdiff(sel, names(assigned))) {
        assigned[d] <<- setdiff(palette_11, assigned)[1]
      }
      assigned[sel]
    })
  }

  # turns driverRef -> color into driver name -> color for the plot legend
  # (in the order in which the drivers were selected)
  color_scale <- function(colors, plot_data) {
    names_lookup <- distinct(plot_data, driverRef, name)
    color_names <- names_lookup$name[match(names(colors), names_lookup$driverRef)]
    keep <- !is.na(color_names)
    scale_color_manual(values = setNames(unname(colors[keep]), color_names[keep]),
                       breaks = color_names[keep])
  }

  plot_colors <- persistent_colors(reactive(input$plot_drivers))
  plot_colors_career <- persistent_colors(reactive(input$plot_drivers_career))
  #_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _

  # Update driver options based on selected plot seasons
  observeEvent({
    input$plot_season_range
    elo_results()
  }, {
    req(elo_results())
    
    race_data <- elo_results()$race_data
    
    drivers_available <- 
      race_data %>%
      filter(year >= input$plot_season_range[1],
             year <= input$plot_season_range[2],
             !is.na(position)) %>%
      distinct(driverRef, forename, surname) %>%
      mutate(name = paste(forename, surname)) %>%
      arrange(name)
    
    choices_named <- setNames(drivers_available$driverRef, drivers_available$name)
    
    updateSelectizeInput(session, "plot_drivers", choices = choices_named, server = TRUE)
  })
  #_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
  
  output$elo_plot <- renderPlot({
    req(elo_results(), input$plot_drivers)
    
    race_data <- elo_results()$race_data
    
    plot_data <- 
      race_data %>%
      filter(driverRef %in% input$plot_drivers,
             year >= input$plot_season_range[1],
             year <= input$plot_season_range[2]) %>%
      mutate(name = paste(forename, surname),
             year_round = paste0(year, ", Round ", round)) %>% 
      arrange(raceId)
    
    
    # Get the unique year-round combinations
    year_round_levels <- unique(plot_data$year_round)
    
    # Display only every n-th tick on the x-axis
    if (input$plot_season_range[1] == input$plot_season_range[2]) {
      
      n_ticks <- 1
      
    } else if ((input$plot_season_range[2] - input$plot_season_range[1]) == 1) {
      
      n_ticks <- 2
      
    } else if ((input$plot_season_range[2] - input$plot_season_range[1]) == 2) {
      
      n_ticks <- 4
      
    } else {
      
      n_ticks <- 10
      
    }
    
    # year-rounds that are displayed on x-axis
    x_ticks <- year_round_levels[seq(1, length(year_round_levels), n_ticks)]
    
    ggplot(plot_data, 
           aes(x = factor(year_round, levels = unique(year_round)), 
               y = elo, color = name, group = name)) +
      geom_line() +
      labs(title = "Driver ELO Over Time",
           y = "ELO") +
      theme_fivethirtyeight() +
      theme(plot.background = element_blank(),
            panel.background = element_blank(),
            legend.position = "bottom",
            legend.title = element_blank(),
            legend.background = element_blank(),
            legend.key = element_rect(fill = "white"),
            axis.title = element_text(size = 16),
            axis.title.y = element_text(margin = margin(t = 0, r = 10,
                                                        b = 0, l = 0)),
            #axis.title.x = element_text(margin = margin(t = 10, r = 0,
            #                                            b = 0, l = 0)),
            axis.title.x = element_blank(),
            axis.text.x = element_text(angle = 45, hjust = 1),
            axis.text = element_text(size = 14),      # Axis tick labels
            plot.title = element_text(size = 18),     # Plot title
            legend.text = element_text(size = 16)  
            ) +

      color_scale(plot_colors(), plot_data) +
      scale_x_discrete(breaks = x_ticks)
    
  })
  #____________________________________________________________________
  #____________________________________________________________________
  
  # 5. ELO over career ------------------------------------------------------
  #__________________________________________________________________________
  
  # Update driver options based on selected plot seasons
  observeEvent({
    elo_results()
  }, {
    req(elo_results())
    
    race_data <- elo_results()$race_data
    
    drivers_available <- 
      race_data %>%
      filter(!is.na(position)) %>%
      distinct(driverRef, forename, surname) %>%
      mutate(name = paste(forename, surname)) %>%
      arrange(name)
    
    choices_named <- setNames(drivers_available$driverRef, drivers_available$name)
    
    updateSelectizeInput(session, "plot_drivers_career",
                         choices = choices_named, server = TRUE)
  })
  #_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
  
  output$elo_plot_career <- renderPlot({
    req(elo_results(), input$plot_drivers_career)
    
    race_data <- elo_results()$race_data
    
    plot_data <- 
      race_data %>%
      filter(driverRef %in% input$plot_drivers_career) %>%
      mutate(name = paste(forename, surname)) %>% 
      group_by(name) %>% 
      # number races, not rows: drivers who shared cars appear twice per race
      mutate(race_number = match(raceId, unique(raceId))) %>%
      ungroup()
    
    elo_race_zero <-
      plot_data %>% 
      distinct(driverRef, .keep_all = TRUE) %>% 
      mutate(race_number = 0,
             elo = elo_results()$params$elo_start)
    
    plot_data %<>%
      bind_rows(elo_race_zero) %>% 
      arrange(name, race_number)
    
    
    ggplot(plot_data, 
           aes(x = race_number, 
               y = elo, color = name)) +
      geom_line() +
      labs(title = "Driver ELO Over Career",
           y = "ELO",
           x = "Race Number") +
      theme_fivethirtyeight() +
      theme(plot.background = element_blank(),
            panel.background = element_blank(),
            legend.position = "bottom",
            legend.title = element_blank(),
            legend.background = element_blank(),
            legend.key = element_rect(fill = "white"),
            axis.title = element_text(size = 16),
            axis.title.y = element_text(margin = margin(t = 0, r = 10,
                                                        b = 0, l = 0)),
            axis.title.x = element_text(margin = margin(t = 10, r = 0,
                                                        b = 0, l = 0)),
            axis.text = element_text(size = 14),      # Axis tick labels
            plot.title = element_text(size = 18),     # Plot title
            legend.text = element_text(size = 16)  
      ) +
      color_scale(plot_colors_career(), plot_data)

  })
  
}

shinyApp(ui = ui, server = server)
