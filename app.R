# Install required libraries if not already installed
# install.packages(c("shiny", "dplyr", "ggplot2", "DT"))

# Load necessary libraries
library(DT)
library(dplyr)
library(data.table)
library(glue)
library(shiny)
library(shinyjs)

ggplot2::theme_bw()

# Load your fantasy football data (ensure this file is in the correct directory)
weekly_lineups_df_rs <- data.table::fread("data/weekly_lineups_df.csv")
weekly_lineups_df_ps <- data.table::fread("data/weekly_lineups_df_playoffs.csv")
weekly_lineups_df <- rbind(weekly_lineups_df_rs, weekly_lineups_df_ps)


lookuptable <- data.table::fread("data/lookuptable.csv")
data.table::setorder(lookuptable, -year, -week, player)


ordered_positions <- c("QB", "RB", "WR", "TE", "FLEX", "K", "DEF")
weekly_lineups_df[, position := factor(position, levels = ordered_positions)]
data.table::setorder(weekly_lineups_df, -year, -week, name, position, -starter_points)

# ---------- Sourcing all the functions
source_functions <- function(dirs = list.dirs("Functions/")[grepl("_Functions", list.dirs("Functions/"))]) {
  
  for (i in 1:length(dirs)) {
    script_files <- list.files(dirs[i], pattern = "\\.R$", full.names = TRUE)
    for (script_file in script_files) {
      source(script_file)
    }
  }
}
source_functions()


#res <- plotAllTimeRecord(lookuptable)

# UI section
ui <- fluidPage(
  titlePanel("Fantasy Football Chili con Carson League Database"),

    mainPanel(
      tabsetPanel(
        tabPanel("Lookup Table", 
                 mainPanel(
                   DT::DTOutput("lookuptable"),
                   width = 12
                   )
        ),
        tabPanel("Match Up Details", DT::dataTableOutput("weekly_linups"), width = 12)
        # ,
        # tabPanel("All-Time Stats", 
        #          fluidRow(width = 12,
        #                   column(width = 6,
        #                         shiny::plotOutput("h2hrs")),
        #                   column(width = 6,
        #                          shiny::plotOutput("atrrs"))
        #                   )
        #          ),
        # tabPanel("Statistiken 2024")
      ),
    ),
  
  # Add custom styles for the modal dialog
  tags$style(HTML("
    .modal-lg {
      width: 90%; /* Set larger width for the modal */
    }
    .modal-title {
      font-size: 24px; /* Increase the size of the title */
      font-weight: bold; /* Make the title bold */
    }
  ")),
  
  # JavaScript to capture clicks on specific Matchup
  tags$script(HTML("
    $(document).on('click', '.matchup_link', function() {
    
      var row = $(this).closest('tr');
      var player_a = row.find('td:nth-child(4)').text();
      var player_b = row.find('td:nth-child(5)').text();
      var yr = row.find('td:nth-child(2)').text();
      var wk = row.find('td:nth-child(3)').text();
      
      Shiny.setInputValue('mu_selected_row', {
        player_a: player_a,
        player_b: player_b,
        year: yr,
        week: wk
      });
      
      setTimeout(() => {
        Shiny.setInputValue('mu_selected_row', null);
      }, 2);
    });
  ")),
  
  tags$head(tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.0.0-beta3/css/all.min.css"))
)

# Server section
server <- function(input, output) {
  
  output$lookuptable <- renderDT({
    datatable(
      lookuptable[, .(Details = paste0("<a href='#' class='matchup_link'><i class='fa fa-eye'></i></a>"),
                                     Jahr = as.integer(year),
                                     Woche = as.integer(week),
                                     Manager = factor(player),
                                     Gegner = factor(opponent),
                                     `Points Scored` = points_for,
                                     `Points Against` = points_against,
                                     WLT = factor(wlt, levels = c("W", "L", "T")),
                                     Platzierung = rank,
                                     Phase = factor(phase, levels = c("RS", "PS")),
                                     `Playoff Runde` = factor(playoff_runde))],
      filter = "top",  # Place filters on top of the columns
      escape = FALSE,
      rownames = FALSE,
      selection = "none",
      options = list(
        autoWidth = TRUE,   # Automatically adjust column widths
        scrollX = TRUE,   # Enable horizontal scrolling
        scrollY = "1080px", # Enable vertical scrolling with fixed height
        paging = FALSE,   # Disable pagination
        dom = "t"
      ),
      class = "cell-border stripe"  # Optional styling
    )  %>%
          formatStyle(
            "Details",
            target = "cell",
            cursor = "pointer"
          )
  })
  
  output$weekly_linups <- DT::renderDataTable({
    
    DT::datatable(
      weekly_lineups_df[, .(Jahr = as.integer(year),
                            Woche = as.integer(week),
                            Manager = factor(name),
                            Teamname = factor(full_team_name),
                            Spieler = factor(full_name),
                            Position = position,
                            Punkte = starter_points,
                            Gegner = factor(name.gegner),
                            `Gegner Team` = factor(full_team_name.gegner))],
      rownames = FALSE,
      selection = "none",
      filter = "top",
      options = list(
        autoWidth = TRUE,   # Automatically adjust column widths
        scrollX= TRUE,
        pageLength = 18,
        dom = "tp"
      ),
      class = "cell-border stripe"  # Optional styling
    )
  })
  
  observeEvent(input$mu_selected_row, {
    
    mu_selected_row <- input$mu_selected_row
    
    if (!is.null(mu_selected_row)) {

      full_clicked_mu <- createMatchupDT(mu_selected_row$year, mu_selected_row$week, mu_selected_row$player_a, mu_selected_row$player_b, weekly_lineups_df)
  
      pfa <- sum(as.numeric(full_clicked_mu$`Punkte A`))
      pfb <- sum(as.numeric(full_clicked_mu$`Punkte B`))

      # Show modal dialog with the filtered table
      showModal(
        matchupModal(mu_selected_row$year, mu_selected_row$week, mu_selected_row$player_a, pfa, pfb, mu_selected_row$player_b, "spec_matchup_table")
      )

      # Render the filtered table inside the modal
      output$spec_matchup_table <- DT::renderDataTable({
        datatable(
          full_clicked_mu,
          escape = FALSE,
          rownames = FALSE,
          selection = "none",
          options = list(
            autoWidth = TRUE,   # Automatically adjust column widths
            scrollY = TRUE,
            scrollX = TRUE,
            paging = FALSE,
            dom = "t"
          ),
          class = "cell-border stripe"  # Optional styling
        )
      }, server = FALSE)
    }
  })
  
  
  # output$h2hrs <- renderPlot({
  #   
  #   res$h2hrs
  #   
  # })
  # 
  # output$atrrs <- renderPlot({
  #   
  #   res$atrrs
  #   
  # })
  
  
}

# Run the application
shinyApp(ui = ui, server = server)
