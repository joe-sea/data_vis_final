library(shiny)
library(bslib)
library(tidyverse)
library(haven)
library(here)

# loading data
raw <- read_dta(
  here("data", "anes_timeseries_cdf_stata_20260205.dta"),
  col_select = c(VCF0004, VCF0101, VCF0104, VCF0105a, VCF0110, VCF0209, VCF0301)
)

# data wrangling. trimming dataset, renaming
anes <- raw |>
  mutate(across(everything(), ~ as.numeric(zap_labels(.x)))) |>
  transmute(
    year = VCF0004,
    age = ifelse(VCF0101 >= 17 & VCF0101 <= 99, VCF0101, NA),
    rating = ifelse(VCF0209 >= 0 & VCF0209 <= 97, VCF0209, NA),
    party3 = case_when(VCF0301 %in% 1:3 ~ "Democrat (1-3 on 7pt)",
                       VCF0301 == 4 ~ "Independent",
                       VCF0301 %in% 5:7 ~ "Republican (5-7 on 7pt)"),
    gender_f = case_when(VCF0104 == 1 ~ "Male", VCF0104 == 2 ~ "Female", VCF0104 == 3 ~ "Other"),
    educ_f = case_when(VCF0110 == 1 ~ "Grade school", VCF0110 == 2 ~ "High school",
                       VCF0110 == 3 ~ "Some college", VCF0110 == 4 ~ "College+"),
    race_f = case_when(VCF0105a == 1 ~ "White", VCF0105a == 2 ~ "Black",
                       VCF0105a == 3 ~ "Asian/Pacific Island", VCF0105a == 4 ~ "Native American",
                       VCF0105a == 5 ~ "Hispanic", VCF0105a == 7 ~ "Other")) |>
  mutate(
    all = "All respondents",
    age_f = cut(age, c(17, 29, 44, 59, Inf), labels = c("18-29", "30-44", "45-59", "60+")),
    birth_year = year - age,
    generation = cut(birth_year, breaks = c(-Inf, 1945, 1964, 1980, 1996, Inf),
                     labels = c("Silent & older (<=1945)", "Baby Boomers (1946-64)",
                                "Gen X (1965-80)", "Millennials (1981-96)", "Gen Z (1997+)"))) |>
  filter(!is.na(year), !is.na(rating))  # the question wasn't asked every year

# save shortened dataset
saveRDS(anes, here("data", "anes_slim.rds"))

# building aesthetic
# names here must match the party3 labels in the data wrangling step above
pal_party <- c("Democrat (1-3 on 7pt)" = "deepskyblue3", "Independent" = "mediumpurple3",
               "Republican (5-7 on 7pt)" = "firebrick")
pal_other <- c("darkorchid4", "darkorange4", "dodgerblue4", "darkolivegreen4", "firebrick4", "wheat4")
group_choices <- c("Everyone" = "all", "Age group" = "age_f", "Generation" = "generation",
                   "Party" = "party3", "Education level" = "educ_f", "Gender" = "gender_f",
                   "Race / ethnicity" = "race_f")

# legend order for each grouping
group_order <- list(
  all = "All respondents",
  age_f = levels(anes$age_f),
  generation = levels(anes$generation),
  party3 = names(pal_party),
  educ_f = c("Grade school", "High school", "Some college", "College+"),
  gender_f = c("Female", "Male", "Other"),
  race_f = c("White", "Black", "Hispanic", "Asian/Pacific Island", "Native American", "Other"))

gen_choices <- levels(anes$generation)

# vjust = -0.5 puts the label left of its line; 1.5 puts it right (used to separate the two 2008 labels)
events <- data.frame(
  year = c(1974, 1980, 2000, 2008, 2008, 2016, 2020),
  label = c("Watergate", "Reagan elected", "Bush v. Gore", "Obama elected", "Housing Market Crash",
            "Trump elected", "COVID-19"),
  vjust = c(-0.5, -0.5, -0.5, -0.5, 1.5, -0.5, -0.5))

theme_anes <- function(base = 15) {
  theme_minimal(base_size = base, base_family = "sans") +
    theme(
      plot.title = element_text(face = "bold", size = base + 10, margin = margin(b = 8)),
      plot.subtitle = element_text(colour = "grey30", margin = margin(b = 22)),
      plot.caption = element_text(colour = "grey30", size = base - 3, hjust = 0, margin = margin(t = 18)),
      plot.margin = margin(20, 25, 20, 20),
      axis.title.y = element_text(colour = "black", margin = margin(r = 14)),
      axis.text = element_text(colour = "black"),
      legend.position = "top", legend.title = element_blank(),
      legend.box.spacing = unit(14, "pt"),
      legend.margin = margin(b = 8),
      plot.title.position = "plot", plot.caption.position = "plot"
    )
}

# UI
ui <- page_sidebar(
  title = "How different Americans feel about big business over time",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#008B45",
                   base_font = font_google("Source Sans 3", local = FALSE)),
  sidebar = sidebar(
    width = 300,
    gap = "20px",
    selectInput("group", "Compare groups by", choices = group_choices, selected = "all"),
    checkboxGroupInput("gens", "Generations to include", choices = gen_choices, selected = gen_choices),
    helpText("Generation is estimated from birth year (survey year minus age)."),
    hr(),
    checkboxInput("show_events", "Show historical events", value = FALSE),
    hr(),
    helpText("Averages are unweighted.")
  ),
  card(plotOutput("trend", height = "620px"), full_screen = TRUE),
  card(
    class = "border-0",
    card_body(
      p(class = "text-muted",
        "Data: ",
        tags$a("American National Election Studies. (2026). ANES Time Series Cumulative Data File (February 5, 2026 version) https://electionstudies.org/data-center/anes-time-series-cumulative-data-file/",
               href = "https://electionstudies.org/data-center/anes-time-series-cumulative-data-file/",
               target = "_blank")),
      p("Weights were not applied, so these results are not nationally representative"),
      p(class = "text-muted",
        "Rating scale: coldest @ 0-96; 97-100 coded as 97, warmest. NAs removed.")
    )
  ) # 0-96 plus 97 (= "97-100 degrees")
)

# SERVER
server <- function(input, output, session) {
  output$trend <- renderPlot({
    d <- anes |>
      filter(as.character(generation) %in% input$gens) |>
      mutate(grp = as.character(.data[[input$group]])) |>
      filter(!is.na(grp)) |>
      group_by(year, grp) |>
      summarise(mean = mean(rating), n = n(), .groups = "drop")

    validate(need(nrow(d) > 0, "Not enough data"))

    d$grp <- factor(d$grp, levels = intersect(group_order[[input$group]], unique(d$grp)))

    cols <- if (input$group == "party3") pal_party
            else if (input$group == "all") c("All respondents" = "#2F5D8C")
            else setNames(rep(pal_other, 3)[seq_along(levels(d$grp))], levels(d$grp))

    group_name <- names(group_choices)[group_choices == input$group]
    sub <- if (input$group == "all") "Average rating, all respondents"
           else paste("Average rating by", group_name)

    p <- ggplot(d, aes(year, mean, colour = grp, group = grp)) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 2.2) +
      scale_colour_manual(values = cols) +
      scale_x_continuous(breaks = scales::breaks_pretty(10)) +
      scale_y_continuous(limits = c(0, 100), expand = expansion(mult = .02)) +
      labs(title = "Feeling thermometer: BIG BUSINESS",
           subtitle = sub, x = NULL,
           y = "Average rating (0 = cold, 100 = warm)") +
      theme_anes()

    if (input$show_events) {
      ev <- events |> filter(year >= min(d$year), year <= max(d$year))
      if (nrow(ev) > 0) {
        p <- p +
          geom_vline(data = ev, aes(xintercept = year), inherit.aes = FALSE,
                     linetype = "dotted", colour = "grey25") +
          geom_text(data = ev, aes(x = year, y = 100, label = label, vjust = vjust), inherit.aes = FALSE,
                    angle = 90, hjust = 1, size = 4, colour = "black")
      }
    }
    p
  })
}

shinyApp(ui, server)
