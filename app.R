#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(tidyverse)
library(shiny)
library(bslib)

# Read in the costs
costs = read_csv("data/wcc_teams_2026.csv") %>% 
  select(group, team, cost) %>% 
  group_by(group) %>% 
  mutate(label = str_c(group, row_number())) %>% 
  ungroup() %>% 
  select(label, team, cost)

calculateCosts = function(x)
{
  if ( length(x) == 0 ) return ( 0 )
  
  tibble(label = x) %>% 
    left_join(costs %>% select(-team), join_by(label)) %>% 
    summarize(total_cost = sum(cost)) %>% 
    pull(total_cost)
}

team_string = function(x)
{
  if ( length(x) == 0 ) return ("")
  
  tibble(label = x) %>% 
    left_join(costs, join_by(label)) %>%
    pull(team) %>% 
    str_flatten(collapse = ";")
}

# Define UI for application that draws a histogram
ui <- page_fluid(

    # Application title
    titlePanel("World Cup Cup Team Selection Tool"),
    
    # Name
#    textInput(
#      "name",
#      "Name",
#      placeholder = "First Last"
#    ),
    
    # Email
#    textInput(
#      "email",
#      "Email address"
#    ),
    
   

    h5("Total team cost may not exceed 60."),
    verbatimTextOutput("total_cost"),

    h5("Selected team labels."),
    verbatimTextOutput("x"),

    h5("Selected teams."),
    verbatimTextOutput("teams"),
    
    h5("Click on teams you wish to select."),
    h5("Click on letters to display different groups."),
    h5("Click the `Update Teams` button to calculate the cost of selected teams."),
    h5("When you have finished your team selection, copy and paste the team labels and selected teams to the Google form."),

    # Total Team Cost
    submitButton(text = "Update Teams"),

    # card with a tab for each group
    navset_card_tab(
      nav_panel("A",
                checkboxGroupInput(
                  "A",
                  "Group A",
                  c(
                    "Mexico (6)" = "A1",
                    "Korea Republic (5)" = "A2",
                    "Czechia (4)" = "A3",
                    "South Africa (3)" = "A4"
                  )
                )),
      nav_panel("B",
                checkboxGroupInput(
                  "B",
                  "Group B",
                  c(
                    "Switzerland (6)" = "B1",
                    "Canada (5)" = "B2",
                    "Qatar (3)" = "B3",
                    "Bosnia and Herzegovina (2)" = "B4"
                  )
                )),
      nav_panel("C",
                checkboxGroupInput(
                  "C",
                  "Group C",
                  c(
                    "Brazil (7)" = "C1",
                    "Morocco (7)" = "C2",
                    "Scotland (4)" = "C3",
                    "Haiti (1)" = "C4"
                  )
                )),
      nav_panel("D",
                checkboxGroupInput(
                  "D",
                  "Group D",
                  c(
                    "USA (6)" = "D1",
                    "Türkiye (5)" = "D2",
                    "Australia (5)" = "D3",
                    "Paraguay (4)" = "D4"
                  )
                )),
      nav_panel("E",
                checkboxGroupInput(
                  "E",
                  "Group E",
                  c(
                    "Germany (7)" = "E1",
                    "Ecuador (5)" = "E2",
                    "Côte d'Ivoire (4)" = "E3",
                    "Curaçao (1)" = "E4"
                  )
                )),
      nav_panel("F",
                checkboxGroupInput(
                  "F",
                  "Group F",
                  c(
                    "Netherlands (7)" = "F1",
                    "Japan (6)" = "F2",
                    "Sweden (4)" = "F3",
                    "Tunisia (4)" = "F4"
                  )
                )),
      nav_panel("G",
                checkboxGroupInput(
                  "G",
                  "Group G",
                  c(
                    "Belgium (7)" = "G1",
                    "IR Iran (5)" = "G2",
                    "Egypt (5)" = "G3",
                    "New Zealand (1)" = "G4"
                  )
                )),
      nav_panel("H",
                checkboxGroupInput(
                  "H",
                  "Group H",
                  c(
                    "Spain (9)" = "H1",
                    "Uruguay (6)" = "H2",
                    "Saudia Arabia (3)" = "H3",
                    "Cabo Verde (2)" = "H4"
                  )
                )),
      nav_panel("I",
                checkboxGroupInput(
                  "I",
                  "Group I",
                  c(
                    "France (9)" = "I1",
                    "Senegal (6)" = "I2",
                    "Norway (5)" = "I3",
                    "Iraq (3)" = "I4"
                  )
                )),
      nav_panel("J",
                checkboxGroupInput(
                  "J",
                  "Group J",
                  c(
                    "Argentina (9)" = "J1",
                    "Austria (5)" = "J2",
                    "Algeria (5)" = "J3",
                    "Jordan (2)" = "J4"
                  )
                )),
      nav_panel("K",
                checkboxGroupInput(
                  "K",
                  "Group K",
                  c(
                    "Portugal (7)" = "K1",
                    "Colombia (6)" = "K2",
                    "Congo DR (4)" = "K3",
                    "Uzbekistan (3)" = "K4"
                  )
                )),
      nav_panel("L",
                checkboxGroupInput(
                  "L",
                  "Group L",
                  c(
                    "England (8)" = "L1",
                    "Croatia (7)" = "L2",
                    "Panama (4)" = "L3",
                    "Ghana (2)" = "L4"
                  )
                ))
    )
)



# Define server logic required to collect input teams
server <- function(input, output)
{
  input_vector = reactive({ c(input$A,
                              input$B,
                              input$C,
                              input$D,
                              input$E,
                              input$F,
                              input$G,
                              input$H,
                              input$I,
                              input$J,
                              input$K,
                              input$L) })
  
  my_costs = reactive({
    if ( length( input_vector() ) == 0 ) return ( 0 )
    calculateCosts( input_vector() )
  })
  
  display_cost = reactive({
    if ( length( input_vector() ) == 0 ) return ( "0" )
    if ( my_costs() > 60 )
      return (paste("Total cost", my_costs(), "is too large."))
    my_costs()
  })
  
  display_teams = reactive({
    if ( length( input_vector() ) == 0 ) return ( " " )
    if ( my_costs() > 60 ) return ( " " )
    team_string( input_vector() )
  })
  
#  output$name = renderText({ input$name })
#  output$email = renderText({ input$email })
  
  display_input = reactive({
    if ( length( input_vector() ) == 0 ) return ( " ")
    if ( my_costs() > 60 ) return ( " " )
    input_vector()
  })
  
  output$total_cost = renderText({ display_cost() })
  output$teams = renderText({ display_teams() })
  output$x = renderText({ display_input() })
}

# Run the application 
shinyApp(ui = ui, server = server)
