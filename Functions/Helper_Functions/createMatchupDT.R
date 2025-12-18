createMatchupDT <- function(yoi, woi, player_a, player_b, weekly_lineups_df) {
  
  # Filter the matchup data based on the clicked player and week
  selected_matchup <- data.table::copy(weekly_lineups_df)
  selected_matchup <- selected_matchup %>%
    filter(name %in% c(player_b, player_a), week == woi, year == yoi)
  
  selected_matchup1 <- selected_matchup[name == player_a, .(`Team A` = full_team_name,
                                                               `Spieler A` = full_name,
                                                               `Punkte A` = starter_points,
                                                               `Position` = position)]
  
  
  
  selected_matchup2 <- selected_matchup[name == player_b, .(`Punkte B` = starter_points,
                                                            `Spieler B` = full_name,
                                                            `Team B` = full_team_name)]
  
  full_mu <- cbind(selected_matchup1, selected_matchup2)
  full_mu
}
