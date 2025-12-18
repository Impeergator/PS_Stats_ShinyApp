matchupModal <- function(yr, w, player_a, pf_a, pf_b, player_b, table_string) {
  
  modalDialog(
    title = tags$div(style = "font-size: 24px; font-weight: bold;",
                     glue::glue("{yr}, W{w} - {player_a} {pf_a} vs. {pf_b} {player_b}")),
    DT::dataTableOutput(table_string),
    easyClose = TRUE,
    footer = modalButton("Close")
  )
}