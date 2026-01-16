library(shiny)
library(tidyverse)
library(readxl)
library(gt)
library(sortable)



# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Quickly Make Comparisons in an Incomplete Round Robin or Double Round Robin"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
          width = 3,
          downloadButton(outputId = "download_example_button",
                         label = "Download an Example File"),
          h4("Instructions"),
          markdown("Load an Excel file containing at least these three columns: `game_id`, `team`, `result`"),
          fileInput(inputId = "file_input",
                    label = "Load a file in the specified format"),
          # actionButton(inputId = "browser_button",
          #              label = "Browser")
        ),

        # Show a plot of the generated distribution
        mainPanel(
          width = 9,
          fluidRow(
            column(width = 3, 
                   uiOutput("sortable_list_ui")),
            column(width = 9,
                   gt_output("display_table"))
          )
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {

  # observeEvent(input$browser_button, ignoreInit = TRUE, {
  #   browser()
  # })
  
  reacting_values <- 
    reactiveValues(
      data_for_display = NULL,
      rankings = NULL
    )
  
  observeEvent(input$file_input, ignoreInit = TRUE, {
    req(input$file_input) 
    
    reacting_values$data_for_display <- 
      read_excel(input$file_input$datapath[1]) %>% 
        mutate(
          result = case_when(
            result == "W"     ~ "W",
            result == "L"     ~ "L",
            result == "D"     ~ "D",
            result == "T"     ~ "D",
            TRUE              ~ result
          )
        ) %>% 
      drop_na(game_id, team, result)
    
    reacting_values$rankings <- 
      reacting_values$data_for_display %>% 
      count(team,
            result) %>% 
      pivot_wider(names_from = result,
                  values_from = n) %>% 
      select(team, W, L, any_of("D")) %>% 
      mutate(across(.cols = everything(),
                    .fns = function(col) {
                      col %>% 
                        replace_na(replace = 0)
                    })) %>% 
      arrange(desc(W), L, desc(pick(any_of("D"))))
    
  })
  
  output$sortable_list_ui <- 
    renderUI({
      
      req(reacting_values$rankings)
      
      sortable::rank_list(text = "Drag to Reorder Teams",
                          labels = unique(reacting_values$rankings$team), 
                          input_id = "sortable_list")
    })
  
  output$display_table <- 
    render_gt({
      
      req(input$sortable_list)
      req(reacting_values$data_for_display)
      req(reacting_values$rankings)
      
      sort_order_table <- 
        tibble(team = input$sortable_list) %>% 
        rowid_to_column()
        
      # browser()
      
      color_palette <- 
        c("great" = "#6d81f2",
          "good" = "#9677e0", 
          "mixed" = "#bf77e0",
          "ok" = "#e0c2ed",
          "bad" = "#e082a3",
          "terrible" = "#d46161",
          "NA" = "#000000",
          "error" = "#e0cc34")
      
      reacting_values$data_for_display %>% 
        select(game_id, team, result) %>% 
        rename(focus = team) %>% 
        left_join(select(reacting_values$data_for_display, game_id, team), 
                  by = c("game_id"), 
                  relationship = "many-to-many") %>% 
        rename(opponent = team) %>% 
        filter(focus != opponent) %>% 
        distinct() %>% 
        select(-game_id) %>% 
        add_row(focus = unique(reacting_values$data_for_display$team),
                opponent = unique(reacting_values$data_for_display$team),
                result = "X") %>% 
        mutate(result = ifelse(is.na(result), "_", result)) %>% 
        group_by(focus, opponent) %>% 
        summarise(result = str_flatten(result),
                  .groups = "keep") %>% 
        ungroup() %>% 
        mutate(
          color = case_when(
            str_detect(result, pattern = "W") & str_detect(result, pattern = "L")      ~ "mixed",
            str_detect(result, pattern = "W") & str_detect(result, pattern = "D")      ~ "good",
            str_detect(result, pattern = "L") & str_detect(result, pattern = "D")      ~ "bad",
            str_detect(result, pattern = "W")                                          ~ "great",
            str_detect(result, pattern = "L")                                          ~ "terrible",
            str_detect(result, pattern = "D")                                          ~ "ok",
            result == "X"                                                              ~ "NA",
            TRUE                                                                       ~ "error"
          )
        ) %>% 
        mutate(color = factor(color, 
                              levels = c("great",
                                         "good", 
                                         "mixed",
                                         "ok",
                                         "bad",
                                         "terrible",
                                         "NA",
                                         "error"))) %>% 
        # mutate(result = fct_relevel(.f = result,
        #                             "W", "L", "X")) %>% 
        pivot_wider(names_from = "opponent", 
                    values_from = c("result", "color"),
                    names_sep = "_"
        ) %>% 
        rename_with(.cols = starts_with("color_"),
                    .fn = function(column_name) {
                      column_name %>% 
                        str_remove("color_") %>% 
                        str_c(., "_color")
                    }) %>% 
        rename_with(.cols = starts_with("result_"),
                    .fn = function(column_name) {
                      column_name %>% 
                        str_remove("result_")
                    }) %>% 
        left_join(y = sort_order_table,
                  by = c("focus" = "team")) %>% 
        arrange(rowid) %>% 
        select(-rowid) %>% 
        left_join(y = reacting_values$rankings,
                  by = c("focus" = "team")) %>% 
        select(team = focus, 
               W, L, any_of("D"), all_of(sort_order_table$team), all_of(paste0(sort_order_table$team, "_color"))) %>% 
        # relocate(Skrlik, .after = Brown) %>%
        gt::gt() %>% 
        data_color(
          columns = all_of(paste0(sort_order_table$team, "_color")),
          target_columns = all_of(sort_order_table$team),
          na_color = "white",
          palette = color_palette
        ) %>% 
        cols_hide(
          columns = all_of(paste0(sort_order_table$team, "_color"))
        ) %>% 
        # gt::data_color(
        #   columns = all_of(rankings$team),
        #   na_color = "white",
        #   palette = c("#6d81f2", "#e38e86","black"),
        #   apply_to = "fill",
        #   alpha = 1
        # ) %>% 
        gt::data_color(
          columns = all_of(sort_order_table$team),
          na_color = "gray70",
          palette = c("black", "black","black"),
          apply_to = "text"
        ) %>% 
        cols_width(
          c(-team, W, L, any_of("D")) ~ px(100)
          # any_of(input$sortable_list)  ~ px(60)
        )
    })

  output$download_example_button <- 
    downloadHandler(
      filename = "Example Partial Round Robin.xlsx",
      content = function(file_path) {
        file.copy(from = "Example Partial Round Robin.xlsx",
                  to = file_path)
      }
    )
}

# Run the application 
shinyApp(ui = ui, server = server)
