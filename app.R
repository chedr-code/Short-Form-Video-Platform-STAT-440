library(shiny)
library(DT)
library(readr)
library(dplyr)
library(ggplot2)
library(leaflet)
library(bslib) 


users = read_csv("https://uofi.box.com/shared/static/fafsgml2a47gwfutbxn8n4a70in1vstr.csv")
city_summary = read_csv("https://uofi.box.com/shared/static/5dqvd6ks4yyn3upshiv4u73422l7pw4v.csv")
videos= read_csv("https://uofi.box.com/shared/static/or53hd72e5v3li478g89cl0plif46db2.csv")

#recoding the levels, because R has  ahard time with 0-5 coding i came up with, reverting to original
users$city_level = factor(users$city_level, 
                          levels = 0:5,
                          labels = c("New 1st", "1st", "2nd", "3rd", "4th", "5th"))
#have they ever interacted w the videos, active vs passive users 
users$acted = ifelse(users$action_rate > 0, "Interacted", "Never interacted")

#view groups based on quartiles of views
users$views_group = cut(users$views, 
                        breaks = c(0, 10, 20, 40, Inf),
                        labels = c("1-10", "11-20", "21-40", "41+"))

#adding implicit interactions to explicit action measures
measures = c("Avg. completion" = "avg_completion",
              "Finish rate" = "finish_rate",
              "Replay rate" = "replay_rate",
              "Quick skip rate" = "skip_rate",
              "Explicit action rate" = "action_rate")

#the groups tested and analysed in the paper
groups= c("Age group" = "age_group",
            "Gender" = "gender",
            "City tier" = "city_level",
            "Community type" = "community_type")

#building out how i want the app to look, tabs and tags in this section 
ui = fluidPage(
  
  theme = bs_theme(bootswatch = "litera"),
  
  titlePanel("Who Engages and Why: Demographics, Content, and Filter Bubbles on a Short-Form Video Platform"),
  
  tabsetPanel(
    #this is the first tab, with basic info about the project
    tabPanel("Overview",
             br(),
             h3("What drives engagement on a short-form video platform?"),
             p("This interctive dashboard explores one week of real viewing data (September 16-22, 2022) from Kuaishou,
        a Chinese short-video platform, collected by Tsinghua University from 6,654 paid volunteer users. This dataset contains 129,483 views from a pool of 31,496 videos and 23,242 real creators."),
             p(" The key topic of this app is relationship between enagagement and demographic features of the platform's audience and it serves as an explorative companion tool for my research paper."),
             p("In this project I measure engagement using explicit and implicit user input, answering the following questions:"),
               p(  "1. How does engagement differ by gender, age and location? "),
               p("  2. How does the “filter bubble” relate to the level of user engagement?"),
              h4("Main findings"),
             tags$ul(
               tags$li("Only 22.4% of users liked, hated,commented, followed, saved or shared anything, so explicit user input is rare."),
               tags$li("Age is the most important engagement factor as users 50 and older watch more of each video,replay more and skip less."),
               tags$li("Rural users and users outside first-tier cities engage slightly more with the content."),
               tags$li("Men and women engage almost identically, but women like and save videos marginally more."),
               tags$li("The variety of a user's feed depends almost entirely on how much they watch, not on whether they interact wiht the content. Since only a week of interactions was provided, it's not clear is the algorithm is able to adapt to the explicit and implicit content to narrow the 'filter bubble'. ")
             ),
             p("Feel free to use the tabs above to familiarize yourself with the video catalogue, visualize main findings of my research, and explore an interactive map of the platform's users.")
    ),
    
    # Second tab  is  interactive data exploration 
    tabPanel("Video Catalogue Data Explorer",
             sidebarLayout(
               sidebarPanel(
                 selectInput("video_cat", "Category", choices = c("All", sort(unique(videos$category)))),
                 sliderInput("video_min_views", "Minimum views", min = 1, max = 50, value = 10),
                 radioButtons("video_sort", "Rank videos by",
                              choices = c("Most viewed" = "views",
                                          "Highest completion" = "completion",
                                          "Most liked" = "likes",
                                          "Most saved" = "saves"))
               ),
               mainPanel(
                 h4("Top videos (search by title or category)"),
                 DTOutput("video_table")
               )
             )
    ),
    # 3. Research findings, visualized 
    tabPanel("Findings",
             sidebarLayout(
               sidebarPanel(
                 radioButtons("group_by", "Compare users by", choices = groups),
                 selectInput("measure", "Engagement measure", choices = measures)
               ),
               mainPanel(
                 h4("Engagement by group"),
                 plotOutput("group_plot", height = 300),
                 verbatimTextOutput("group_summary"),
                 h4("Feed diversity: share of the 36 categories each user saw"),
                 plotOutput("bubble_plot", height = 300),
                 verbatimTextOutput("bubble_summary")
               )
             )
    ),
    
    # 4. map!!!
    tabPanel("Map",
             sidebarLayout(
               sidebarPanel(
                 sliderInput("min_users", "Minimum users per city", min = 1, max = 50, value = 10),
                 checkboxGroupInput("tier", "City tier",
                                    choices = c("New 1st tier" = 0, "1st tier" = 1, "2nd tier" = 2,
                                                "3rd tier" = 3, "4th tier" = 4, "5th tier" = 5),
                                    selected = 0:5),
                 p("Circle size = number of users. Hover over a city for details.")
               ),
               mainPanel(
                 leafletOutput("map", height = 450),
                 br(),
                 DTOutput("city_table")
               )
             )
    ),
    
    # 5. About the Project
    tabPanel("About the Project",
             br(),
             h4("Research questions"),
             tags$ol(
               tags$li("How does engagement differ by gender, age and location?"),
               tags$li("How does the “filter bubble” relate to the level of user engagement?")
             ),
             h4("Data"),
             p("One week (September 16-22, 2022) of real viewing logs from Kuaishou, a Chinese short-video platform,
        collected by Tsinghua University from 10,000 paid volunteers aged 20+ through a phone proxy app, with informed
        consent and ethics committee approval. The public week covers 129,483 viewings by 6,654 users of 31,496 videos
        from 23,242 creators."),
             p("Shang, Yu, et al. (2025). A Large-Scale Dataset With Behavior, Attributes, and Content of Mobile
        Short-Video Platform. Tsinghua University."),
             a("Dataset on GitHub", href = "https://github.com/tsinghua-fib-lab/ShortVideo_dataset"),
             
             h4("How the data was prepared"),
             tags$ul(
               tags$li("English video titles were scraped from the university's server (31,496 files)."),
               tags$li("Tags, cities, city tiers and community types were machine-translated from Chinese with Google Translate."),
               tags$li("105,410 duplicate rows were removed, and the data was split into one row per viewing, so each viewing is counted once."),
               tags$li("City coordinates were matched for 86% of users and leftover literal mistranslations (e.g. Rizhao as \"sunshine\") were corrected by hand.")
             ),
             
             h4("How engagement was measured"),
             tags$ul(
               tags$li(strong("Implicit: "), "share of each video watched (completion), watching to the end, replaying (1.5x the video length or more), and skipping within 3 seconds."),
               tags$li(strong("Explicit: "), "likes, comments, follows, saves, shares and dislikes."),
               tags$li(strong("Feed diversity: "), "the share of the platform's 36 top-level categories a user saw."),
               tags$li("All measures are averaged per user, so very active users don't outweigh everyone else.")
             ),
             
             h4("Statistical methods"),
             p("Welch t-tests and chi-square tests (gender), one-way ANOVA with Tukey and Kruskal-Wallis tests (age and
        location, with location re-tested controlling for age), and a linear regression of feed diversity on videos
        watched and interaction status (filter bubble). All tests used a 0.05 significance level."),
             
             h4("Limitations"),
             tags$ul(
               tags$li("Only one week of data, so long-term trends and how feeds narrow over time can't be observed."),
               tags$li("Volunteers were paid and aged 20+, so they may not represent all users."),
               tags$li("Machine translation can mislabel tags, categories and cities."),
               tags$li("Locations are at the city level, and community type is unknown for about 36% of users.")
             ),
             
             h4("Project files"),
             p("The R scripts, cleaned data, slides and paper are available on GitHub:"),
             a("Project repository on GitHub", href = "https://github.com/chedr-code/Short-Form-Video-Platform-STAT-440"),
             
             h4("Author"),
             p("Masha Omelchak, STAT 440: Statistical Data Management, University of Illinois Urbana-Champaign")
    )
    )
  )




server = function(input, output) {
  
  # Data Explorer: top videos
  output$video_table = renderDT({
    shown <- videos[videos$views >= input$video_min_views, ]
    if (input$video_cat != "All") shown <- shown[shown$category == input$video_cat, ]
    shown <- shown[order(-shown[[input$video_sort]]), ]
    
    data.frame(Title = shown$title_en,
               Category = shown$category,
               `Length (s)` = round(shown$duration),
               Views = shown$views,
               `Completion %` = shown$completion,
               `Skip %` = shown$skip,
               Likes = shown$likes,
               Saves = shown$saves,
               Shares = shown$shares,
               check.names = FALSE)
  })
  
  # Results: engagement by the chosen group
  output$group_plot = renderPlot({
    by_group = users |>
      filter(!is.na(.data[[input$group_by]])) |>
      group_by(group = .data[[input$group_by]]) |>
      summarise(value = mean(.data[[input$measure]], na.rm = TRUE))
    
    ggplot(by_group, aes(x = group, y = value)) +
      geom_col(fill = "dodgerblue4") +
      scale_y_continuous(labels = scales::percent) +
      labs(x = names(groups)[groups == input$group_by],
           y = names(measures)[measures == input$measure]) +
      theme_minimal()
  })
  
  output$group_summary = renderText({
    by_group <- users |>
      filter(!is.na(.data[[input$group_by]])) |>
      group_by(group = .data[[input$group_by]]) |>
      summarise(value = mean(.data[[input$measure]], na.rm = TRUE))
    top <- by_group[which.max(by_group$value), ]
    low <- by_group[which.min(by_group$value), ]
    paste0("Highest ", names(measures)[measures == input$measure], ": ", top$group,
           " (", round(100 * top$value, 1), "%)\n",
           "Lowest: ", low$group, " (", round(100 * low$value, 1), "%)")
  })
  
  # Results: feed diversity by videos watched, interacted vs. never interacted
  output$bubble_plot = renderPlot({
    ggplot(users, aes(x = views_group, y = filter_bubble, fill = acted)) +
      geom_boxplot(outlier.alpha = 0.2) +
      scale_y_continuous(labels = scales::percent) +
      scale_fill_manual(values = c("Interacted" = "dodgerblue4", "Never interacted" = "grey70")) +
      labs(x = "Videos watched", y = "Share of categories seen", fill = NULL) +
      theme_minimal() +
      theme(legend.position = "top")
  })
  
  output$bubble_summary = renderText({
    medians <- users |>
      group_by(acted) |>
      summarise(views = median(views), cats = median(n_categories))
    paste0("Median categories seen: ", medians$cats[1], " (", medians$acted[1], ", median ",
           medians$views[1], " videos) vs. ", medians$cats[2], " (", medians$acted[2], ", median ",
           medians$views[2], " videos).\n",
           "Within each viewing group the two boxes are nearly the same as such, the variety depends on how much users watch.")
  })
  
  # Map
  output$map = renderLeaflet({
    req(input$tier)
    cities <- city_summary[city_summary$users >= input$min_users &
                             city_summary$city_level %in% input$tier, ]
    
    labels = lapply(paste0(
      "<b>", cities$city, "</b><br>",
      "Number of Users: ", cities$users, "<br>",
      "Women: ", cities$pct_women, "%<br>",
      "Men: ", cities$pct_men, "%<br>",
      "Under 50: ", cities$pct_under50, "%<br>",
      "Completion Rate: ", cities$completion, "%<br>",
      "Quick skip Rate: ", cities$skip, "%<br>",
      "Took an explicit action: ", cities$pct_acted, "%<br>",
      "Top 3 categories: ", cities$top_categories), htmltools::HTML)
    
    leaflet(cities) |>
      addProviderTiles(providers$Esri.WorldStreetMap) |>
      addCircleMarkers(lng = ~lng,
                       lat = ~lat,
                       radius = ~sqrt(users),
                       stroke = FALSE,
                       fillOpacity = 0.6,
                       color = "turquoise",
                       label = labels)
  })
  
  output$city_table = renderDT({
    req(input$tier)
    cities <- city_summary[city_summary$users >= input$min_users &
                             city_summary$city_level %in% input$tier, ]
    data.frame(City = cities$city,
               Users = cities$users,
               `% Women` = cities$pct_women,
               `% Under 50` = cities$pct_under50,
               `Completion %` = cities$completion,
               `Skip %` = cities$skip,
               `% Took action` = cities$pct_acted,
               `Top categories` = cities$top_categories,
               check.names = FALSE)
  })
}


shinyApp(ui = ui, server = server)