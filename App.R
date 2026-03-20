library(shiny)
library(shinydashboard)
library(tidyverse)
library(countrycode)

# Convert starlink country codes
starlink$Country.Code <- countrycode(
  starlink$country,
  origin = "iso2c",
  destination = "iso3c"
)

starlink_countries <- unique(starlink$Country.Code)

# ---------------- UI ----------------

ui <- dashboardPage(
  
  dashboardHeader(title = "Global Internet Dashboard"),
  
  dashboardSidebar(
    
    sidebarMenu(
      menuItem("Overview", tabName="overview", icon=icon("chart-line")),
      menuItem("Country Analysis", tabName="country", icon=icon("flag")),
      menuItem("Digital Divide", tabName="divide", icon=icon("globe")),
      menuItem("Starlink Impact", tabName="starlink", icon=icon("satellite"))
    ),
    
    sliderInput(
      "year",
      "Select Year",
      min=min(internet_long$Year),
      max=max(internet_long$Year),
      value=max(internet_long$Year)
    ),
    
    selectInput(
      "region",
      "Select Region",
      choices=unique(merged_data$Region)
    )
    
  ),
  
  dashboardBody(
    
    tags$head(
      tags$style(HTML("
.main-header .logo { width: 320px; }
.main-header .navbar { margin-left: 320px; }
"))
    ),
    
    tabItems(
      
      # ---------------- OVERVIEW ----------------
      
      tabItem(tabName="overview",
              
              h2("Global Internet Connectivity & Digital Divide Analysis"),
              
              fluidRow(
                
                valueBoxOutput("avgInternet"),
                valueBoxOutput("totalCountries"),
                valueBoxOutput("maxInternet")
                
              ),
              
              box(
                width=12,
                plotOutput("globalTrend"),
                uiOutput("trendInsight")
              )
              
      ),
      
      # ---------------- COUNTRY ANALYSIS ----------------
      
      tabItem(tabName="country",
              
              fluidRow(
                
                box(
                  width=6,
                  plotOutput("topCountries"),
                  uiOutput("topInsight")
                ),
                
                box(
                  width=6,
                  plotOutput("bottomCountries"),
                  uiOutput("bottomInsight")
                )
                
              )
              
      ),
      
      # ---------------- DIGITAL DIVIDE ----------------
      
      tabItem(tabName="divide",
              
              fluidRow(
                
                box(
                  width=6,
                  plotOutput("regionPlot"),
                  uiOutput("regionInsight")
                ),
                
                box(
                  width=6,
                  plotOutput("incomePlot"),
                  uiOutput("incomeInsight")
                )
                
              )
              
      ),
      
      # ---------------- STARLINK ----------------
      
      tabItem(tabName="starlink",
              
              fluidRow(
                
                box(
                  width=6,
                  plotOutput("starlinkImpact"),
                  uiOutput("starlinkImpactInsight")
                ),
                
                box(
                  width=6,
                  plotOutput("starlinkRegion"),
                  uiOutput("starlinkRegionInsight")
                )
                
              ),
              
              fluidRow(
                
                box(
                  width=12,
                  title="Overall Insights from the Analysis",
                  status="primary",
                  uiOutput("finalInsights")
                )
                
              )
              
      )
      
    )
    
  )
  
)

# ---------------- SERVER ----------------

server <- function(input, output) {
  
  year_data <- reactive({
    
    internet_long %>%
      filter(Year == input$year)
    
  })
  
  # ---------------- KPI ----------------
  
  output$avgInternet <- renderValueBox({
    
    valueBox(
      round(mean(year_data()$Internet_Users,na.rm=TRUE),1),
      "Average Internet Usage (%)",
      icon=icon("globe"),
      color="blue"
    )
    
  })
  
  output$totalCountries <- renderValueBox({
    
    valueBox(
      n_distinct(year_data()$Country.Name),
      "Countries Analyzed",
      icon=icon("flag"),
      color="green"
    )
    
  })
  
  output$maxInternet <- renderValueBox({
    
    valueBox(
      round(max(year_data()$Internet_Users,na.rm=TRUE),1),
      "Highest Internet Usage (%)",
      icon=icon("wifi"),
      color="purple"
    )
    
  })
  
  # ---------------- GLOBAL TREND ----------------
  
  output$globalTrend <- renderPlot({
    
    trend <- internet_long %>%
      group_by(Year) %>%
      summarise(avg_usage=mean(Internet_Users,na.rm=TRUE))
    
    ggplot(trend,aes(Year,avg_usage))+
      geom_line(size=1)+
      geom_point()+
      labs(
        title="Global Internet Usage Growth",
        x="Year",
        y="Average Internet Users (%)"
      )
    
  })
  
  output$trendInsight <- renderUI({
    
    avg <- round(mean(year_data()$Internet_Users,na.rm=TRUE),1)
    
    tags$ul(
      tags$li("Global internet penetration has steadily increased over time."),
      tags$li(paste("Average global internet usage in selected year:",avg,"%")),
      tags$li("This trend reflects expansion of digital infrastructure worldwide.")
    )
    
  })
  
  # ---------------- TOP COUNTRIES ----------------
  
  output$topCountries <- renderPlot({
    
    top10 <- year_data() %>%
      arrange(desc(Internet_Users)) %>%
      slice(1:10)
    
    ggplot(top10,
           aes(reorder(Country.Name,Internet_Users),Internet_Users))+
      geom_col()+
      coord_flip()+
      labs(title="Top 10 Countries by Internet Usage")
    
  })
  
  output$topInsight <- renderUI({
    
    top <- year_data() %>%
      arrange(desc(Internet_Users)) %>%
      slice(1)
    
    tags$ul(
      tags$li("These countries show the highest internet penetration globally."),
      tags$li(paste("Most connected country:",top$Country.Name)),
      tags$li("High connectivity indicates strong digital infrastructure.")
    )
    
  })
  
  # ---------------- LOWEST COUNTRIES ----------------
  
  output$bottomCountries <- renderPlot({
    
    bottom10 <- year_data() %>%
      arrange(Internet_Users) %>%
      slice(1:10)
    
    ggplot(bottom10,
           aes(reorder(Country.Name,Internet_Users),Internet_Users))+
      geom_col()+
      coord_flip()+
      labs(title="Lowest Internet Access Countries")
    
  })
  
  output$bottomInsight <- renderUI({
    
    low <- year_data() %>%
      arrange(Internet_Users) %>%
      slice(1)
    
    tags$ul(
      tags$li("These countries have the lowest internet connectivity."),
      tags$li(paste("Least connected country:",low$Country.Name)),
      tags$li("Infrastructure limitations may affect connectivity levels.")
    )
    
  })
  
  # ---------------- REGION ----------------
  
  output$regionPlot <- renderPlot({
    
    region_data <- merged_data %>%
      filter(Region == input$region)
    
    region_avg <- region_data %>%
      group_by(Year) %>%
      summarise(avg_usage=mean(Internet_Users,na.rm=TRUE))
    
    ggplot(region_avg,aes(Year,avg_usage))+
      geom_line(size=1)+
      labs(title=paste("Internet Growth in",input$region))
    
  })
  
  output$regionInsight <- renderUI({
    
    tags$ul(
      tags$li(paste("This graph shows internet growth trends in",input$region,"region.")),
      tags$li("Regional infrastructure strongly affects connectivity levels."),
      tags$li("Different regions exhibit varying adoption rates.")
    )
    
  })
  
  # ---------------- INCOME ----------------
  
  output$incomePlot <- renderPlot({
    
    income_avg <- merged_data %>%
      group_by(IncomeGroup) %>%
      summarise(avg_usage=mean(Internet_Users,na.rm=TRUE))
    
    ggplot(income_avg,
           aes(reorder(IncomeGroup,avg_usage),avg_usage))+
      geom_col()+
      coord_flip()+
      labs(title="Internet Usage by Income Group")
    
  })
  
  output$incomeInsight <- renderUI({
    
    tags$ul(
      tags$li("Internet penetration increases with national income."),
      tags$li("High income countries show highest connectivity."),
      tags$li("This pattern highlights the digital divide.")
    )
    
  })
  
  # ---------------- STARLINK IMPACT ----------------
  
  output$starlinkImpact <- renderPlot({
    
    latest <- internet_long %>%
      filter(Year == max(Year))
    
    latest <- latest %>%
      mutate(
        Starlink = ifelse(
          Country.Code %in% starlink_countries,
          "Starlink Present",
          "No Starlink"
        )
      )
    
    compare <- latest %>%
      group_by(Starlink) %>%
      summarise(avg_usage=mean(Internet_Users,na.rm=TRUE))
    
    ggplot(compare,
           aes(Starlink,avg_usage,fill=Starlink))+
      geom_col(width=0.6)+
      labs(title="Internet Usage: Starlink vs Non-Starlink Countries")
    
  })
  
  output$starlinkImpactInsight <- renderUI({
    
    tags$ul(
      tags$li("This chart compares internet usage in countries with and without satellite internet."),
      tags$li("Satellite infrastructure may expand connectivity in remote regions."),
      tags$li("Satellite networks complement traditional broadband.")
    )
    
  })
  
  # ---------------- STARLINK REGION ----------------
  
  output$starlinkRegion <- renderPlot({
    
    regions <- merged_data %>%
      filter(Country.Code %in% starlink_countries) %>%
      group_by(Region) %>%
      summarise(count=n_distinct(Country.Code))
    
    ggplot(regions,
           aes(reorder(Region,count),count,fill=Region))+
      geom_col()+
      coord_flip()+
      labs(title="Starlink Presence by Region")
    
  })
  
  output$starlinkRegionInsight <- renderUI({
    
    tags$ul(
      tags$li("Shows regional distribution of satellite internet infrastructure."),
      tags$li("Higher values indicate broader satellite coverage."),
      tags$li("Satellite connectivity may help bridge digital gaps.")
    )
    
  })
  
  # ---------------- FINAL INSIGHTS ----------------
  
  output$finalInsights <- renderUI({
    
    avg_usage <- round(mean(year_data()$Internet_Users,na.rm=TRUE),1)
    
    tags$ul(
      tags$li("Global internet connectivity has grown significantly over time."),
      tags$li(paste("Average global internet penetration in selected year:",avg_usage,"%")),
      tags$li("High-income countries consistently demonstrate higher connectivity."),
      tags$li("Significant regional differences indicate uneven digital infrastructure."),
      tags$li("Some countries still face substantial connectivity challenges."),
      tags$li("Satellite internet may play a key role in improving connectivity in remote areas."),
      tags$li("Overall analysis highlights the ongoing global effort to bridge the digital divide.")
    )
    
  })
  
}

shinyApp(ui, server)
