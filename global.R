library(rio)
library(tidyverse)
library(logger)
teams <- import("CollegeFootballRankings2025.csv")
model <- readRDS("CFB_reg.rds")

home <- tabPanel(
  title = "Home",
  titlePanel("Home"),
  sidebarLayout(
    sidebarPanel( 
      selectInput("team", label = h3("Team"), choices =unique(teams$Team)),
      
      uiOutput("selection_ui"),
                  
                   width = 3),
    mainPanel(
      tabPanel(
        title = "Predictions",
        textOutput("results")
      
      )
    )
  )
)