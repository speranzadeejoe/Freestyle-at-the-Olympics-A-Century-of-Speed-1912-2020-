library(shiny)
library(bslib)
library(plotly)
library(ggplot2)
library(dplyr)
library(stringr)
library(forcats)
library(scales)

## Load and prepare data 
data_path <- "olympic_swimming.csv"   
raw <- read.csv(data_path, stringsAsFactors = FALSE)
freestyle <- raw %>% filter(Stroke == "Freestyle")

parse_time <- function(x) {
  x <- str_trim(x)
  is_time <- str_detect(x, "^[0-9:.]+$") & !is.na(x) & x != ""
  out <- rep(NA_real_, length(x))
  parts <- str_split(x[is_time], ":")
  secs <- sapply(parts, function(p) {
    p <- as.numeric(p); n <- length(p)
    if (n == 1) return(p[1])
    if (n == 2) return(p[1] * 60 + p[2])
    if (n == 3) return(p[1] * 3600 + p[2] * 60 + p[3])
    NA_real_
  })
  out[is_time] <- secs
  out
}

freestyle <- freestyle %>%
  mutate(time_s = parse_time(Results),
         Gender = factor(Gender, levels = c("Men", "Women")))

individual <- freestyle %>%
  filter(`Relay.` == 0, !is.na(time_s)) %>%
  mutate(
    dist_m = as.numeric(str_remove(`Distance..in.meters.`, "m")),
    dist_label = fct_reorder(`Distance..in.meters.`, dist_m),
    event_group = ifelse(dist_m <= 200, "Sprint (50-200m)", "Distance (400m+)"),
    event_group = factor(event_group, levels = c("Sprint (50-200m)", "Distance (400m+)"))
  )

NAVY <- "#1B3A5C"; GOLD <- "#E8873B"; GREY <- "grey70"

theme_app <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13, color = "grey10"),
    plot.subtitle = element_text(color = "grey40", size = 10),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    legend.position = "bottom",
    axis.text = element_text(color = "grey20"),
    axis.title = element_text(color = "grey10"),
    strip.background = element_rect(fill = "grey92", color = NA),
    strip.text = element_text(face = "bold", color = "grey10")
  )

all_decades_choices <- sort(unique(paste0(floor(individual$Year / 10) * 10, "s")))
all_event_choices <- sort(unique(as.character(individual$dist_label)))

## ---- UI ----
ui <- page_navbar(
  title = "Freestyle at the Olympics: Interactive Data Story",
  theme = bs_theme(
    version = 5, bootswatch = "flatly",
    primary = "#1B3A5C", secondary = "#E8873B",
    base_font = font_google("Inter"), heading_font = font_google("Inter")
  ),

  nav_panel("Fig 1: Overall improvement",
    card(
      card_header("Gold-medal time, % faster than earliest result, by gender"),
      selectInput("event_filter1", "Focus on an event:",
                  choices = c("All events (combined)", all_event_choices),
                  selected = "All events (combined)"),
      plotlyOutput("plot1", height = "480px")
    )
  ),

  nav_panel("Fig 2: Sprint vs Distance",
    card(
      card_header("Finishing time by gender, Sprint vs Distance"),
      selectInput("gender_filter2", "Filter by gender:",
                  choices = c("Both", "Men", "Women"), selected = "Both"),
      plotlyOutput("plot2", height = "480px")
    )
  ),

  nav_panel("Fig 3: National dominance",
    card(
      card_header("Podium finishes by country and decade"),
      plotlyOutput("plot3", height = "480px")
    )
  ),

  nav_panel("Fig 4: Gender gap",
    card(
      card_header("Gender gap in gold-medal time over the century"),
      selectInput("event_filter4", "Focus on an event:",
                  choices = c("All events (combined)", all_event_choices),
                  selected = "All events (combined)"),
      plotlyOutput("plot4", height = "480px")
    )
  ),

  nav_panel("Fig 5: Event improvement",
    card(
      card_header("% improvement by individual event"),
      selectInput("gender_filter5", "Filter by gender:",
                  choices = c("Both", "Men", "Women"), selected = "Both"),
      plotlyOutput("plot5", height = "480px")
    )
  ),

  nav_panel("Fig 6: Global participation",
    card(
      card_header("Number of competing nations by Games"),
      sliderInput("year_filter6", "Year range:",
                  min = min(individual$Year), max = max(individual$Year),
                  value = c(min(individual$Year), max(individual$Year)),
                  step = 4, sep = ""),
      plotlyOutput("plot6", height = "480px")
    )
  )
)

## ---- Server----
server <- function(input, output, session) {

  ## Figure 1
  output$plot1 <- renderPlotly({
    gold_times <- individual %>%
      filter(Rank == 1) %>%
      group_by(dist_m, Gender) %>%
      filter(n() >= 3) %>%
      mutate(baseline = time_s[which.min(Year)],
             pct_improvement = (baseline - time_s) / baseline * 100) %>%
      ungroup()

    if (input$event_filter1 != "All events (combined)") {
      gold_times <- gold_times %>% filter(as.character(dist_label) == input$event_filter1)
    }

    g1 <- ggplot(gold_times, aes(x = Year, y = pct_improvement, color = Gender,
                                   text = paste0("Year: ", Year, "<br>Event: ", dist_label,
                                                  "<br>% faster: ", round(pct_improvement, 1)))) +
      geom_point(alpha = 0.45, size = 1.6) +
      geom_smooth(aes(group = Gender), method = "loess", se = FALSE, linewidth = 1.1) +
      scale_color_manual(values = c("Men" = NAVY, "Women" = GOLD)) +
      labs(title = "Freestyle swimmers are dramatically faster than a century ago",
           x = "Year", y = "% faster than earliest result", color = "Gender") +
      theme_app

    ggplotly(g1, tooltip = "text")
  })

  ## Figure 2
  output$plot2 <- renderPlotly({
    g2_data <- individual
    if (input$gender_filter2 != "Both") {
      g2_data <- g2_data %>% filter(Gender == input$gender_filter2)
    }
    g2 <- ggplot(g2_data, aes(x = Gender, y = time_s, fill = Gender,
                                text = paste0("Gender: ", Gender, "<br>Time: ", round(time_s, 1), "s"))) +
      geom_boxplot(width = 0.5, outlier.alpha = 0.4, linewidth = 0.4) +
      facet_wrap(~ event_group, scales = "free_y") +
      scale_fill_manual(values = c("Men" = NAVY, "Women" = GOLD)) +
      labs(title = "Gains were not shared equally between event types",
           x = NULL, y = "Finishing time (seconds)", fill = "Gender") +
      theme_app

    ggplotly(g2, tooltip = "text")
  })

  ## Figure 3
  output$plot3 <- renderPlotly({
    decade_data <- individual %>%
      filter(Rank %in% c(1, 2, 3)) %>%
      mutate(decade = paste0(floor(Year / 10) * 10, "s"))

    top_teams <- decade_data %>% count(Team, name = "total_medals") %>%
      slice_max(total_medals, n = 8) %>% pull(Team)

    heat_data <- decade_data %>% filter(Team %in% top_teams) %>%
      count(Team, decade, name = "medals") %>%
      mutate(Team = factor(Team, levels = rev(top_teams)))

    all_decades <- sort(unique(decade_data$decade))
    heat_grid <- expand.grid(Team = factor(rev(top_teams), levels = rev(top_teams)),
                              decade = all_decades) %>%
      left_join(heat_data, by = c("Team", "decade")) %>%
      mutate(medals = ifelse(is.na(medals), 0, medals),
             medals_fill = ifelse(medals == 0, NA_real_, medals))

    g3 <- ggplot(heat_grid, aes(x = decade, y = Team,
                                  text = paste0("Team: ", Team, "<br>Decade: ", decade,
                                                 "<br>Podium finishes: ", medals))) +
      geom_tile(aes(fill = medals_fill), color = "white", linewidth = 0.6) +
      scale_fill_gradient(low = "#C9D9E8", high = NAVY, na.value = "grey93", name = "Podium\nfinishes") +
      labs(title = "A handful of nations captured most of that speed", x = NULL, y = NULL) +
      theme_app +
      theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1))

    ggplotly(g3, tooltip = "text")
  })

  ## Figure 4
  output$plot4 <- renderPlotly({
    gap_source <- individual
    if (input$event_filter4 != "All events (combined)") {
      gap_source <- gap_source %>% filter(as.character(dist_label) == input$event_filter4)
    }

    gap_data <- gap_source %>%
      filter(Rank == 1) %>%
      group_by(dist_m, Year) %>%
      filter(all(c("Men", "Women") %in% Gender)) %>%
      summarise(men_time = time_s[Gender == "Men"][1],
                women_time = time_s[Gender == "Women"][1], .groups = "drop") %>%
      mutate(pct_gap = (women_time - men_time) / men_time * 100) %>%
      filter(!is.na(pct_gap))

    g4 <- ggplot(gap_data, aes(x = Year, y = pct_gap,
                                 text = paste0("Year: ", Year, "<br>Gap: ", round(pct_gap, 1), "%"))) +
      geom_point(color = GREY, alpha = 0.5, size = 1.6) +
      geom_smooth(method = "loess", se = FALSE, color = NAVY, linewidth = 1.1) +
      geom_hline(yintercept = 0, linetype = "dashed", color = GOLD, linewidth = 0.6) +
      labs(title = "The gender gap has narrowed, but never closed",
           x = "Year", y = "% slower than men's time") +
      theme_app

    ggplotly(g4, tooltip = "text")
  })

  ## Figure 5
  output$plot5 <- renderPlotly({
    slope_data <- individual %>%
      filter(Rank == 1) %>%
      group_by(dist_label, Gender) %>%
      filter(n() >= 3) %>%
      summarise(first_time = time_s[which.min(Year)],
                last_time = time_s[which.max(Year)], .groups = "drop") %>%
      mutate(pct_change = (first_time - last_time) / first_time * 100,
             event_gender = paste(dist_label, Gender))

    if (input$gender_filter5 != "Both") {
      slope_data <- slope_data %>% filter(Gender == input$gender_filter5)
    }

    g5 <- ggplot(slope_data, aes(x = reorder(event_gender, pct_change), y = pct_change, fill = Gender,
                                   text = paste0("Event: ", dist_label, " (", Gender, ")",
                                                  "<br>% faster: ", round(pct_change, 1)))) +
      geom_col(width = 0.6) +
      coord_flip() +
      scale_fill_manual(values = c("Men" = NAVY, "Women" = GOLD)) +
      labs(title = "Some individual events improved far more than others",
           x = NULL, y = "% faster (first Games vs most recent)", fill = "Gender") +
      theme_app

    ggplotly(g5, tooltip = "text")
  })

  ## Figure 6
  output$plot6 <- renderPlotly({
    participation_data <- individual %>%
      filter(Year >= input$year_filter6[1], Year <= input$year_filter6[2]) %>%
      group_by(Year) %>%
      summarise(n_countries = n_distinct(Team), .groups = "drop")

    g6 <- ggplot(participation_data, aes(x = Year, y = n_countries,
                                           text = paste0("Year: ", Year, "<br>Nations: ", n_countries))) +
      geom_area(fill = NAVY, alpha = 0.25) +
      geom_line(color = NAVY, linewidth = 1) +
      geom_point(color = GOLD, size = 1.8) +
      labs(title = "The sport has quietly gone global",
           x = "Year", y = "Number of nations") +
      theme_app

    ggplotly(g6, tooltip = "text")
  })
}

shinyApp(ui = ui, server = server)
