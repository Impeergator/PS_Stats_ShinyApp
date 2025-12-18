createHeadToHeadMatchupHistoryDT <- function(player_a, player_b, weekly_lineups_df) {
  
  dd <- data.table::copy(weekly_lineups_df)
  
  dt1 <- dd[name == player_a & name.gegner == player_b]
  dt1 <- dt1[, .(Points_scored_A = round(sum(starter_points), 2)), c("year", "week")]
  
  dt2 <- dd[name == player_b & name.gegner == player_a]
  dt2 <- dt2[, .(Points_scored_B = round(sum(starter_points), 2)), c("year", "week")]
  
  final <- base::merge(dt1, dt2)
  final[, let(WLT    = ifelse(Points_scored_A > Points_scored_B, "W", ifelse(Points_scored_A < Points_scored_B, "L", "T")),
              Name_A = player_a,
              Name_B = player_b,
              View   = paste0("<a href='#' class='matchup_link'><i class='fa fa-eye'></i></a>"))]
  
  data.table::setorder(final, -year, -week)
  final
}