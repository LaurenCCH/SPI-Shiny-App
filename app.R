library(shinyWidgets)
library(shiny)
library(tidyverse)
library(tigris)
library(viridis)
library(statebins)
library(raster)
library(maps)
library(mapproj)
library(ggthemes)
library(readxl)
library(datasets)
library(reshape2)
library(gt)

#Reading in data

spi_dat <- readRDS("data/processed/spi_dat_test_1.rds") %>%
  filter(state != "District of Columbia")

spi_dat0 <- spi_dat %>%
  rename("Overall Score" = "Basic Human Needs") %>% 
  dplyr::select(-c(asian, native_amer_or_alaskan, Code))


spi_dat_test <- readRDS("data/processed/spi_dat_test.rds") %>%
  filter(state != "District of Columbia") %>%
  rename("Percentage of the Population that is White (Non-Hispanic)" = "Percentage of the Population that is White",
         "Percentage of the Population that is Fully Vaccinated" = "Percentage of Population that is Fully Vaccinated")

#Getting data for US map
us <- map_data("state")

spi_map <- spi_dat

spi_map[[1]] <- tolower(spi_map[[1]])

map_dat <- left_join(us, spi_map, by = c("region" = "state"))

#Pivoting data for use in plots/tables
spi_melt <- melt(spi_dat, id.vars = 'state', variable.name = 'measure')

#Creating vectors of measures in each main category
cols_1 <- c("Overall Basic Human Needs Score", "Overall Nutrition and Basic Medical Care Score", 
            "Overall Water and Sanitation Score","Overall Shelter Score",  "Overall Personal Safety Score", 
            "Food insecurity (% of households)", "Maternal mortality (deaths/100,000)", 
            "Infant Mortality Rate (deaths/1,000)", "Youth preventative medical (% of pop.)", 
            "Youth preventative dental (% of pop.)",
            "Clean and safe water (% of pop.)", "Drinking water violations (% of facilities)", 
            "Water fluoridation (% of pop.)",
            "Housing problems (% of households)", "Availability of affordable housing (units/100 tenants)", 
            "Homelessness (% of pop.)", "Unsheltered homeless (percent of homeless pop.)",
            "Violent crime rate (deaths/100,000)", "Murder rate (deaths/100,000)", 
            "Property crime (incidents/100,000)", "Traffic deaths (deaths/100,000)",
            "Perceived safety (% of pop.)" )

cols_2 <- c("Overall Foundations of Wellbeing Score", "Overall Access to Basic Knowledge Score",
            "Overall Access to Information and Communications Score",
            "Overall Health and Wellness Score",
            "Overall Environmental Quality Score",
            "Preschool enrollment (% of pop.)",
            "High school incompletion (% of pop.)", 
            "Math proficiency (% proficient)", "Reading proficiency (% proficient)", 
            "Financial Literacy (0=low; 6=high)", "Urban access to broadband (% without)", 
            "Rural access to broadband (% without)", 
            "Income parity in broadband", "Home computer with fixed broadband (% of pop.)",
            "Adult obesity rate (% of pop.)", "Prevalence of overweight youth (% of pop.)",
            "Life expectancy (age in years)", "Cost burden of treatment (% of pop.)",
            "Suicide rate (deaths/100,000)", "Drug overdose deaths (deaths/100,000)",
            "Carbon dioxide emissions (million metric tons/capita)", "Air pollution (µg/m³)",
            "Pesticide exposure (reported exposures/100,000)", 
            "Renewable energy consumption (% of total energy)")


cols_3 <- c("Overall Opportunity Score", "Overall Personal Rights Score", 
            "Overall Personal Freedom and Choice Score", "Overall Inclusiveness Score", 
            "Overall Access to Advanced Education Score", "Women in state legislatures (% of leg.)", 
            "Voter turnout (% of pop.)",
            "Robust election process (0=low; 100=high)", "Corruption (6=low; 30=high)",
            "Early marriage (marriages/1,000)", "Teenage birth rate (births/1,000)",
            "Quality of public transportation", "Like what I do every day (% of pop.)",
            "Gender pay gap (dollars)", "Employment discrimination (charges/100,000)",
            "Access to disability support services (% of pop.)", 
            "Hate group concentration (groups/100,000)",
            "Percent with 2- or 4-year college degree (% of pop.)", 
            "Percent with an advanced degree (% of pop.)",
            "College retention rate (% of pop.)")

#Designating measures where higher values are worse

high_bad <- c("Food insecurity (% of households)", "Maternal mortality (deaths/100,000)",
              "Infant Mortality Rate (deaths/1,000)", "Drinking water violations (% of facilities)",
              "Housing problems (% of households)", "Homelessness (% of pop.)", 
              "Unsheltered homeless (percent of homeless pop.)", "Violent crime rate (deaths/100,000)",
              "Murder rate (deaths/100,000)", "Property crime (incidents/100,000)",
              "Traffic deaths (deaths/100,000)", "High school incompletion (% of pop.)",
              "Urban access to broadband (% without)",  "Rural access to broadband (% without)", 
              "Adult obesity rate (% of pop.)", "Prevalence of overweight youth (% of pop.)",
              "Cost burden of treatment (% of pop.)", "Suicide rate (deaths/100,000)",
              "Drug overdose deaths (deaths/100,000)", "Carbon dioxide emissions (million metric tons/capita)",
              "Air pollution (µg/m³)", "Pesticide exposure (reported exposures/100,000)", 
              "Corruption (6=low; 30=high)", "Early marriage (marriages/1,000)" , 
              "Teenage birth rate (births/1,000)", "Gender pay gap (dollars)", 
              "Employment discrimination (charges/100,000)", "Hate group concentration (groups/100,000)")   

#Creating vectors of measures in each sub-category

m1 <- c("Overall Nutrition and Basic Medical Care Score","Food insecurity (% of households)", "Maternal mortality (deaths/100,000)", 
        "Infant Mortality Rate (deaths/1,000)", "Youth preventative medical (% of pop.)", 
        "Youth preventative dental (% of pop.)")



m2 <- c("Overall Water and Sanitation Score","Clean and safe water (% of pop.)", "Drinking water violations (% of facilities)", 
        "Water fluoridation (% of pop.)")

m3 <- c("Overall Shelter Score","Housing problems (% of households)", "Availability of affordable housing (units/100 tenants)", 
        "Homelessness (% of pop.)", "Unsheltered homeless (percent of homeless pop.)")

m4 <- c("Overall Personal Safety Score", "Violent crime rate (deaths/100,000)", "Murder rate (deaths/100,000)", 
        "Property crime (incidents/100,000)", "Traffic deaths (deaths/100,000)",
        "Perceived safety (% of pop.)" )

m5 <- c("Overall Access to Basic Knowledge Score", 
        "Preschool enrollment (% of pop.)", "High school incompletion (% of pop.)", 
        "Math proficiency (% proficient)", "Reading proficiency (% proficient)", 
        "Financial Literacy (0=low; 6=high)")


m6 <- c("Overall Access to Information and Communications Score",
        "Urban access to broadband (% without)", "Rural access to broadband (% without)", 
        "Income parity in broadband", "Home computer with fixed broadband (% of pop.)" )

m7 <- c("Overall Health and Wellness Score",
        "Adult obesity rate (% of pop.)", "Prevalence of overweight youth (% of pop.)",
        "Life expectancy (age in years)", "Cost burden of treatment (% of pop.)",
        "Suicide rate (deaths/100,000)", "Drug overdose deaths (deaths/100,000)")

m8 <- c("Overall Environmental Quality Score",
        "Carbon dioxide emissions (million metric tons/capita)", "Air pollution (µg/m³)",
        "Pesticide exposure (reported exposures/100,000)", 
        "Renewable energy consumption (% of total energy)" )

m9 <- c("Overall Personal Rights Score", "Women in state legislatures (% of leg.)", "Voter turnout (% of pop.)",
        "Robust election process (0=low; 100=high)", "Corruption (6=low; 30=high)")

m10 <- c("Overall Personal Freedom and Choice Score", "Early marriage (marriages/1,000)", "Teenage birth rate (births/1,000)",
         "Quality of public transportation", "Like what I do every day (% of pop.)")

m11 <- c( "Overall Inclusiveness Score", "Gender pay gap (dollars)", "Employment discrimination (charges/100,000)",
          "Access to disability support services (% of pop.)", 
          "Hate group concentration (groups/100,000)")

m12 <- c("Overall Access to Advanced Education Score", "Percent with 2- or 4-year college degree (% of pop.)", 
         "Percent with an advanced degree (% of pop.)",
         "College retention rate (% of pop.)")

#Renaming categories to represent overall scores

spi_dat0 <- spi_dat %>%
  dplyr::select(-c(asian, native_amer_or_alaskan, Code)) %>%
  rename("Overall Basic Human Needs Score" = "Basic Human Needs") %>%
  rename("Overall Foundations of Wellbeing Score" = "Foundations of Wellbeing") %>%
  rename("Overall Opportunity Score" = "Opportunity") %>%
  rename("Overall Nutrition and Basic Medical Care Score" = "Nutrition and Basic Medical Care") %>%
  rename("Overall Water and Sanitation Score" = "Water and Sanitation") %>%
  rename("Overall Shelter Score" = "Shelter") %>%
  rename("Overall Personal Safety Score" = "Personal Safety") %>%
  rename("Overall Access to Basic Knowledge Score" = "Access to Basic Knowledge") %>%
  rename("Overall Access to Information and Communications Score" = "Access to Information and Communications") %>%
  rename("Overall Health and Wellness Score" = "Health and Wellness") %>%
  rename("Overall Environmental Quality Score" = "Environmental Quality") %>%
  rename("Overall Personal Rights Score" = "Personal Rights") %>%
  rename("Overall Personal Freedom and Choice Score" = "Personal Freedom and Choice") %>%
  rename("Overall Inclusiveness Score" = "Inclusiveness") %>%
  rename("Overall Access to Advanced Education Score" = "Access to Advanced Education")


#Giving each state a number that represents its ranking by median household income
spi_row <- spi_dat %>%
  arrange(desc(median_income)) %>%
  mutate(row_num = row_number())


#Creating the function that finds the 14 states of most similar median income for a given state input

get_neighbors <- function(x) {
  
  if (x > 44) {
    a = 50 - x
    b = 14 - a
    neighbors <- spi_row %>%
      filter(x - b <= row_num & row_num <= 50)
    return(neighbors)
  } 
  else if (x < 8){
    c <- 15 - x
    neighbors <- spi_row %>%
      filter(x + c >= row_num & row_num >= 1)
    return(neighbors)
  }
  
  else {
    neighbors <- spi_row %>%
      filter(x - 7 <= row_num & row_num <= x + 7)
    return(neighbors)
    
  }
}

# Define UI for application
ui <- fluidPage(
  
  # Application title
  titlePanel(strong("US Social Progress Index")),
  
  
  # Tab one, US map and state scorecards
  tabsetPanel(
    tabPanel("Overview and State Scorecards", br(), br(), sidebarLayout(
      position = "left",
      sidebarPanel(p("The following interactive visualizations are designed to allow the user to explore 
                     the 2018 US States Social Progress Index (SPI) data.",  
                     a("This data", href = "https://socialprogress.blog/2018-social-progress-index-us-states/"),  
                     "was published in April, 2018 by the non-profit organization Social Progress Imperative 
                     and compares quality of life through various dimensions across all 50 states.  
                     The Social Progress Index: US States was created to complement economic measures, 
                     such as GDP per capita, by highlighing important issues for 
                     everyday Americans that go unnoticed when only looking at a state's economic changes.
                     Secondary data sources used in the project are", 
                     a("COVID-19 vaccination rate data as of May 16th, 2021 
                     from ourworldindata.org, ", href = "https://ourworldindata.org/us-states-vaccinations"),
                     a("COVID-19 death rate data as of May 16th from Statista, ", 
                     href = "https://www.statista.com/statistics/1109011/coronavirus-covid19-death-rates-us-by-state/"), 
                     a("median income data from the American Community Survey, ",
                     href = "https://worldpopulationreview.com/state-rankings/median-household-income-by-state"), 
                     a("unemployment rates from the Bureau of Labor Statistics, ", href = "https://www.bls.gov/lau/lastrk18.htm"), 
                     a("2019 Census Bureau racial/ethnic makeup data, ", href = "https://www.visualcapitalist.com/visualizing-u-s-population-by-race/"), "and",
                     a("poverty rate data from the American Community Survey.", href = "https://worldpopulationreview.com/state-rankings/poverty-rate-by-state")), 
                   br(),
                   br(),
                   p(strong("Color-Coded Map")),
                   p("Want to explore performance across the USA? Select a measure below."),
                   
                   selectInput(inputId = "measure",
                               label = "",
                               choices = list("Social Progress Index",
                                              "Basic Human Needs", 
                                              "Foundations of Wellbeing",
                                              "Opportunity", 
                                              "Nutrition and Basic Medical Care", 
                                              "Water and Sanitation", 
                                              "Shelter", "Personal Safety", 
                                              "Access to Basic Knowledge", 
                                              "Access to Information and Communications",
                                              "Health and Wellness",
                                              "Environmental Quality", 
                                              "Personal Rights", 
                                              "Personal Freedom and Choice",
                                              "Inclusiveness",
                                              "Access to Advanced Education"),
                               selected = "Social Progress Index"
                   ), p(strong("Full State Scorecards")), p(("Want to dive deeper?  Choose a state below to view its full scorecard.")),
                   selectInput(inputId = "d_states",
                               label = "",
                               choices = as.list(state.name),
                               selected = "Alabama"
                   ), p("The median scores displayed in the tables are calculated as 
                  the median of the given state and the 14 states who are most 
                  similar to the given state in median household income.  If the 
                  state performs within the expected range, that is the
                  score falls within the middle 50% (IQR), then
                  the score is colored yellow."), p("If the state underperforms, then
                  the score is colored red.  If the state overperforms, then the 
                  score is colored green.")
      ),
      
      mainPanel(fluidRow(uiOutput("measure_chose")), fluidRow(plotOutput("mapPlot"), width = "100%"), fluidRow(headerPanel("")),
                fluidRow(headerPanel("")), fluidRow(headerPanel("")),
                fluidRow(uiOutput("state_chose"), fluidRow(uiOutput("spi_over")),
                         fluidRow(headerPanel("")), 
                         fluidRow(column(width = 4,
                                         tableOutput("table_1")),
                                  column(width = 4, tableOutput("table_2")), column(width = 4, tableOutput("table_3"))))))),
    
    #Tab 2, scatterplots of relationships
    tabPanel("Exploring Relationships", br(), br(), sidebarLayout(
      position = "left",
      sidebarPanel(p(strong("Exploring Relationships")), 
                   p("Want to explore the relationship between an SPI measure and another demographic factor?  
                     Choose a measure and a demographic variable of interest."),
                   helpText("Please note that COVID-19 vaccination rates are as of 
                        May 16th, 2021 and COVID-19 death rates are as of May 22nd, 2021."),
                   
                   selectInput(inputId = "meas_var",
                               label = "",
                               choices = list("Social Progress Index",
                                              "Basic Human Needs", 
                                              "Foundations of Wellbeing",
                                              "Opportunity", 
                                              "Nutrition and Basic Medical Care", 
                                              "Water and Sanitation", 
                                              "Shelter", "Personal Safety", 
                                              "Access to Basic Knowledge", 
                                              "Access to Information and Communications",
                                              "Health and Wellness",
                                              "Environmental Quality", 
                                              "Personal Rights", 
                                              "Personal Freedom and Choice",
                                              "Inclusiveness",
                                              "Access to Advanced Education"),
                               selected = "Social Progress Index"
                   ), 
                   selectInput(inputId = "other_var",
                               label = "",
                               choices = list(
                                 "Median Household Income",
                                 "Percentage of the Population that is Fully Vaccinated",
                                 "Percentage of the Population that is White (Non-Hispanic)",
                                 "Percentage of the Population that is Black",
                                 "Percentage of the Population that is Hispanic",
                                 "Poverty Rate",
                                 "COVID-19 Deaths Per 100,000 People"), 
                               selected = "Median Household Income"
                   ),
                   p("Want to explore the relationship between two SPI measures?  
                     Choose two measures below."),
                   selectInput(inputId = "meas_2",
                               label = "",
                               choices = list("Social Progress Index",
                                              "Basic Human Needs", 
                                              "Foundations of Wellbeing",
                                              "Opportunity", 
                                              "Nutrition and Basic Medical Care", 
                                              "Water and Sanitation", 
                                              "Shelter", "Personal Safety", 
                                              "Access to Basic Knowledge", 
                                              "Access to Information and Communications",
                                              "Health and Wellness",
                                              "Environmental Quality", 
                                              "Personal Rights", 
                                              "Personal Freedom and Choice",
                                              "Inclusiveness",
                                              "Access to Advanced Education"),
                               selected = "Social Progress Index"
                   ),
                   selectInput(inputId = "meas_3",
                               label = "",
                               choices = list("Social Progress Index",
                                              "Basic Human Needs", 
                                              "Foundations of Wellbeing",
                                              "Opportunity", 
                                              "Nutrition and Basic Medical Care", 
                                              "Water and Sanitation", 
                                              "Shelter", "Personal Safety", 
                                              "Access to Basic Knowledge", 
                                              "Access to Information and Communications",
                                              "Health and Wellness",
                                              "Environmental Quality", 
                                              "Personal Rights", 
                                              "Personal Freedom and Choice",
                                              "Inclusiveness",
                                              "Access to Advanced Education"),
                               selected = "Basic Human Needs"
                   )
      ),
      mainPanel(uiOutput("meas_2_chose"), plotOutput("pointPlot"), 
                uiOutput("meas_3_chose"), plotOutput("pointPlot2"), 
                headerPanel(""), headerPanel("")
      ))),
    
    #Tab 3, bar plot for comparing states
    tabPanel("Comparing States", sidebarLayout(
      position = "left",
      sidebarPanel(p("Want to compare the performance of different states?"),
                   p("Select up to 5 measures and up to 5 states below."),
                   helpText("Click on the desired measure or state in the drop-down menu to add it.  
                        To remove a measure or state, simply click on it in the main bar
                        and hit the 'backspace' key."),
                   selectizeInput(
                     inputId = "comp_meas",
                     label = "",
                     choices = c("Social Progress Index",
                                 "Basic Human Needs", 
                                 "Foundations of Wellbeing",
                                 "Opportunity", 
                                 "Nutrition and Basic Medical Care", 
                                 "Water and Sanitation", 
                                 "Shelter", "Personal Safety", 
                                 "Access to Basic Knowledge", 
                                 "Access to Information and Communications",
                                 "Health and Wellness",
                                 "Environmental Quality", 
                                 "Personal Rights", 
                                 "Personal Freedom and Choice",
                                 "Inclusiveness",
                                 "Access to Advanced Education"),
                     selected = c("Basic Human Needs", 
                                  "Foundations of Wellbeing",
                                  "Opportunity"), multiple = TRUE, 
                     options = list(maxItems = 5))
                   , 
                   selectizeInput(
                     inputId = "comp_state",
                     label = "",
                     choices = state.name,
                     selected = c("Alabama", "Alaska", "Arizona"), multiple = TRUE, 
                     options = list(maxItems = 5)))
      ,
      mainPanel(plotOutput("barPlot")))
    )
    
    
    
  ))

# Define server logic


server <- function(input, output) {
  
  
  #Output for US map
  output$mapPlot <- renderPlot({
    
    ggplot() +
      geom_map(data=us, map=us,
               aes(x=long, y=lat, map_id=region),
               fill="#ffffff", color="#ffffff", size=0.15) +
      geom_map(data = map_dat, map = us,
               aes(fill = eval(as.name(input$measure)), map_id=region),
               color="#ffffff", size=0.15) +
      coord_map("polyconic") +
      theme_map() +
      scale_fill_viridis(name = "Score")
  })
  
  #Output for first table
  tab_1 <- reactive({ # <-- Reactive function here
    
    #Filtering for chosen state
    spi_row_spec <- spi_row %>%
      filter(state == input$d_states)
    
    #Grabbing income num to use in neighbors function
    num <- spi_row_spec$row_num
    
    #Using neighbors function to get 14 similar states
    neighbors <- get_neighbors(num)
    
    #Grabbing numeric columns
    neighbors_0 <- neighbors %>%
      dplyr::select_if(is.numeric)
    
    #Pivoting to use in table, filtering for chosen state, rounding decimals to 2 places
    spi_test <- melt(spi_dat0, id.vars = 'state', variable.name = 'measure') %>%
      filter(state == input$d_states) %>% dplyr::select(c(measure, value)) %>%
      rename("Value" = "value") %>% mutate(Value = as.numeric(Value)) %>% mutate_if(is.numeric, round, 2)
    
    #Getting the median scores
    neighbor_col_1 <- summarise_all(neighbors_0, median, na.rm = TRUE) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("Median Score" = "value")
    
    #Getting 25% mark
    neighbor_col_2 <- summarise_all(neighbors_0, quantile, probs = c(.25), na.rm = T) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("perc_25" = "value")
    
    #Getting 75% mark
    neighbor_col_3 <- summarise_all(neighbors_0, quantile, probs = c(.75), na.rm = T) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("perc_75" = "value")
    
    #Binding cols to add median, 25%, and 75%
    final_neighbor <- neighbor_col_1 %>%
      bind_cols(neighbor_col_2) %>%
      bind_cols(neighbor_col_3) %>%
      bind_cols(spi_test) %>%
      dplyr::select(measure, Value, `Median Score`, perc_25, perc_75)
    
    #Filtering for table 1 by category
    spi_test_1 <- final_neighbor %>%
      filter(measure %in% cols_1)
    
    #Creating final table, color coding scores by where they fall relative to the IQR
    spi_test_1 %>%
      mutate_if(is.numeric, round, 2) %>%
      gt(rowname_col = "measure") %>%
      tab_row_group(label = "Personal Safety", rows = measure %in% m4) %>%
      tab_row_group(label = "Shelter", rows = measure %in% m3) %>%
      tab_row_group(label = "Water and Sanitation", rows = measure %in% m2) %>%
      tab_row_group(label = "Nutrition and Basic Medical Care", rows = measure %in% m1) %>%
      tab_row_group(label = "", rows = measure == "Overall Basic Human Needs Score") %>%
      tab_header(title = "Basic Human Needs") %>%
      tab_style(style = cell_fill(color = "#E15D5D"),
                locations = cells_body(columns = Value, rows = (Value < perc_25) & !(measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#E15D5D"),
                locations = cells_body(columns = Value, rows = (Value > perc_75) & (measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#94FF7A"),
                locations = cells_body(columns = Value, rows = (Value > perc_75) & !(measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#94FF7A"),
                locations = cells_body(columns = Value, rows = (Value < perc_25) & (measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#FFFE5F"),
                locations = cells_body(columns = Value, rows = (perc_25 <= Value) & (perc_75 >= Value))) %>%
      
      cols_hide(columns = c(perc_25, perc_75))
    
  })
  
  #Output for second table
  tab_2 <- reactive({ # <-- Reactive function here
    
    #Filtering for chosen state
    spi_row_spec <- spi_row %>%
      filter(state == input$d_states)
    
    #Grabbing income num to use in neighbors function
    num <- spi_row_spec$row_num
    
    #Using neighbors function to get 14 similar states
    neighbors <- get_neighbors(num)
    
    #Grabbing numeric columns
    neighbors_0 <- neighbors %>%
      dplyr::select_if(is.numeric)
    
    #Pivoting to use in table, filtering for chosen state, rounding decimals to 2 places
    spi_test <- melt(spi_dat0, id.vars = 'state', variable.name = 'measure') %>%
      filter(state == input$d_states) %>% dplyr::select(c(measure, value)) %>%
      rename("Value" = "value") %>% mutate(Value = as.numeric(Value)) %>% mutate_if(is.numeric, round, 2)
    
    #Getting the median scores
    neighbor_col_1 <- summarise_all(neighbors_0, median, na.rm = TRUE) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("Median Score" = "value")
    
    #Getting 25% mark
    neighbor_col_2 <- summarise_all(neighbors_0, quantile, probs = c(.25), na.rm = T) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("perc_25" = "value")
    
    #Getting 75% mark
    neighbor_col_3 <- summarise_all(neighbors_0, quantile, probs = c(.75), na.rm = T) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("perc_75" = "value")
    
    #Binding cols to add median, 25%, and 75%
    final_neighbor <- neighbor_col_1 %>%
      bind_cols(neighbor_col_2) %>%
      bind_cols(neighbor_col_3) %>%
      bind_cols(spi_test) %>%
      dplyr::select(measure, Value, `Median Score`, perc_25, perc_75)
    
    #Filtering for table 2 by category
    spi_test_2 <- final_neighbor %>%
      filter(measure %in% cols_2)
    
    #Creating final table, color coding scores by where they fall relative to the IQR   
    spi_test_2 %>%
      mutate_if(is.numeric, round, 2) %>%
      gt(rowname_col = "measure") %>%
      tab_row_group(label = "Environmental Quality", rows = measure %in% m8) %>%
      tab_row_group(label = "Health and Wellness", rows = measure %in% m7) %>%
      tab_row_group(label = "Access to Information and Communications", rows = measure %in% m6) %>%
      tab_row_group(label = "Access to Basic Knowledge", rows = measure %in% m5) %>%
      tab_row_group(label = "", rows = measure == "Overall Foundations of Wellbeing Score") %>%
      tab_header(title = "Foundations of Wellbeing") %>%
      tab_style(style = cell_fill(color = "#E15D5D"),
                locations = cells_body(columns = Value, rows = (Value < perc_25) & !(measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#E15D5D"),
                locations = cells_body(columns = Value, rows = (Value > perc_75) & (measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#94FF7A"),
                locations = cells_body(columns = Value, rows = (Value > perc_75) & !(measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#94FF7A"),
                locations = cells_body(columns = Value, rows = (Value < perc_25) & (measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#FFFE5F"),
                locations = cells_body(columns = Value, rows = (perc_25 <= Value) & (perc_75 >= Value))) %>%
      
      cols_hide(columns = c(perc_25, perc_75))
    
  })
  
  #Output for table 3
  tab_3 <- reactive({ # <-- Reactive function here
    
    #Filtering for chosen state
    spi_row_spec <- spi_row %>%
      filter(state == input$d_states)
    
    #Grabbing income num to use in neighbors function
    num <- spi_row_spec$row_num
    
    #Using neighbors function to get 14 similar states
    neighbors <- get_neighbors(num)
    
    #Grabbing numeric columns
    neighbors_0 <- neighbors %>%
      dplyr::select_if(is.numeric)
    
    #Pivoting to use in table, filtering for chosen state, rounding decimals to 2 places
    spi_test <- melt(spi_dat0, id.vars = 'state', variable.name = 'measure') %>%
      filter(state == input$d_states) %>% dplyr::select(c(measure, value)) %>%
      rename("Value" = "value") %>% mutate(Value = as.numeric(Value)) %>% mutate_if(is.numeric, round, 2)
    
    #Getting the median scores
    neighbor_col_1 <- summarise_all(neighbors_0, median, na.rm = TRUE) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("Median Score" = "value")
    
    #Getting 25% mark
    neighbor_col_2 <- summarise_all(neighbors_0, quantile, probs = c(.25), na.rm = T) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("perc_25" = "value")
    
    #Getting 75% mark
    neighbor_col_3 <- summarise_all(neighbors_0, quantile, probs = c(.75), na.rm = T) %>%
      dplyr::select(-c(row_num)) %>%
      pivot_longer(cols = everything()) %>%
      rename("perc_75" = "value")
    
    #Binding cols to add median, 25%, and 75%
    final_neighbor <- neighbor_col_1 %>%
      bind_cols(neighbor_col_2) %>%
      bind_cols(neighbor_col_3) %>%
      bind_cols(spi_test) %>%
      dplyr::select(measure, Value, `Median Score`, perc_25, perc_75)
    
    
    #Filtering for table 3 by category
    spi_test_3 <- final_neighbor %>%
      filter(measure %in% cols_3)
    
    #Creating final table, color coding scores by where they fall relative to the IQR   
    spi_test_3 %>%
      mutate_if(is.numeric, round, 2) %>%
      gt(rowname_col = "measure") %>%
      tab_row_group(label = "Access to Advanced Education", rows = measure %in% m12) %>%
      tab_row_group(label = "Inclusiveness", rows = measure %in% m11) %>%
      tab_row_group(label = "Personal Freedom and Choice", rows = measure %in% m10) %>%
      tab_row_group(label = "Personal Rights", rows = measure %in% m9) %>%
      tab_row_group(label = "", rows = measure == "Overall Opportunity Score") %>%
      tab_header(title = "Opportunity") %>%
      tab_style(style = cell_fill(color = "#E15D5D"),
                locations = cells_body(columns = Value, rows = (Value < perc_25) & !(measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#E15D5D"),
                locations = cells_body(columns = Value, rows = (Value > perc_75) & (measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#94FF7A"),
                locations = cells_body(columns = Value, rows = (Value > perc_75) & !(measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#94FF7A"),
                locations = cells_body(columns = Value, rows = (Value < perc_25) & (measure %in% high_bad))) %>%
      
      tab_style(style = cell_fill(color = "#FFFE5F"),
                locations = cells_body(columns = Value, rows = (perc_25 <= Value) & (perc_75 >= Value))) %>%
      
      
      
      cols_hide(columns = c(perc_25, perc_75))
    
  })
  
  #Header for measure chosen for US map
  output$measure_chose <- renderUI({ 
    strong(h2(input$measure))
  })
  
  
  table_header <- reactive({ # <-- Reactive function here
    
    filt <- spi_melt %>% 
      filter(state == input$d_states) %>% 
      filter(measure == "Social Progress Index") 
    
    filt$value
  })
  
  #Header for scorecard
  output$state_chose <- renderUI({ 
    strong(h2(paste("Full Scorecard for", input$d_states)))
  })
  
  
  #Subheader for tables
  output$spi_over <- renderUI({ 
    (h3(paste("Overall Social Progress Score:", table_header())))
  })
  
  #Header for first scatterplot
  output$meas_2_chose <- renderUI({ 
    strong(h3(paste(input$meas_var, "vs.", input$other_var)))
  })
  
  #Header for second scatterplot
  output$meas_3_chose <- renderUI({ 
    strong(h3(paste(input$meas_2, "vs.", input$meas_3)))
  })
  
  #Outputting table 1
  output$table_1 <- render_gt ({
    tab_1()
  })
  
  #Outputting table 2
  output$table_2 <- render_gt ({
    tab_2()
  })
  
  #Outputting table 3
  output$table_3 <- render_gt ({
    tab_3()
  })
  
  #Scatterplot with other demographic variables
  output$pointPlot <- renderPlot({
    ggplot(data = spi_dat_test) +
      geom_point(aes(y = eval(as.name(input$meas_var)), x = eval(as.name(input$other_var))), 
                 color = '#481567FF') +
      geom_smooth(aes(y = eval(as.name(input$meas_var)), x = eval(as.name(input$other_var))), 
                  se = F, color = '#1F968BFF') +
      labs(y = input$meas_var, x = input$other_var) +
      theme_minimal()
  })
  
  #Scatterplot of measures
  output$pointPlot2 <- renderPlot({
    ggplot(data = spi_dat_test) +
      geom_point(aes(y = eval(as.name(input$meas_2)), x = eval(as.name(input$meas_3))), 
                 color = '#481567FF') +
      geom_smooth(aes(y = eval(as.name(input$meas_2)), x = eval(as.name(input$meas_3))), 
                  se = F, color = '#1F968BFF') +
      labs(y = input$meas_2, x = input$meas_3) +
      theme_minimal()
  })
  
  #Filtering data for bar plot
  tab_bar <- reactive({ # <-- Reactive function here
    
    spi_melt %>% 
      filter(state %in% input$comp_state) %>% 
      filter(measure %in% input$comp_meas) 
  })
  
  #Bar plot to compare states
  output$barPlot <- renderPlot({
    
    ggplot(tab_bar(), aes(x = measure, y = as.numeric(value), group = state)) +
      geom_bar(aes(fill = state), position = "dodge", stat='identity') +
      labs(x = "Measure(s)", y = "Score", fill = "State") +
      theme_minimal() +
      theme(axis.title = element_text(size = 15),
            legend.title = element_text(size = 13), 
            legend.text = element_text(size = 13),
            axis.text = element_text(size = 12)) +
      coord_flip() +
      scale_fill_viridis_d(direction = -1)
  })
  
}

# Run the application 
shinyApp(ui = ui, server = server)