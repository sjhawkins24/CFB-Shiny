
library(shiny)

# Define server logic required to draw a histogram
function(input, output, session) {

    output$results <- renderText({
      
       team <- input$team
       log_info(team)
       selected_opponent <- input$opponent
       log_info(selected_opponent)
       selected_points_allowed <- as.numeric(input$points_allowed)
       log_info(selected_points_allowed)
       selected_points_scored <- as.numeric(input$points_scored)
       log_info(selected_points_scored)
       win <- ifelse(input$result == "W", 1, 0)
       log_info(win)
       #Check if the opponent is ranked 
       opp <- teams %>%
         filter(grepl(selected_opponent, Team))
       opp_rank <- opp$`AP/CFP`[nrow(opp)] != "--"
       
       pred_data <- teams %>%
         filter(Team == team &
                opponent == selected_opponent) %>%
         mutate(points_allowed = selected_points_allowed, 
                points_scored = selected_points_scored, 
                point_differential = selected_points_scored - selected_points_allowed, 
                OT = 0, 
                OT_num = 0,
                win_loss = win, 
                home_game = ifelse(TRUE, 1, 0), 
                ranked_opponent = opp_rank)
       
     rank_change <- predict(model, pred_data)[1]
     
     text_result <- ifelse(input$result == "W", "beat", "lose to")
     direction <- ifelse(rank_change > 0, "move down by", "move up by")
     paste("If the", team, text_result, selected_opponent, "by",
           abs(selected_points_scored - selected_points_allowed), 
           "points, they will", 
           direction, 
           round(abs(rank_change)), 
           "ranking point")

    })
    
    output$selection_ui <- renderUI({
     
      selected_team <- input$team
      team_schedule <- teams %>%
        filter(Team == selected_team) %>%
        mutate(date = mdy(paste(date, "2025"))) %>% 
        filter(date > Sys.time())
      
      tagList(
        selectInput("opponent", label = h3("Opponent"), choices = team_schedule$opponent ),
        
        
        selectInput("result", label = h3("Result"), choices =  c("W", "L")),
        
        textInput("points_allowed", label = h3("Points Allowed"), value = 0),
        textInput("points_scored", label = h3("Points Scored"), value = 0),
        
        
        
        
      )
      
    })

}
