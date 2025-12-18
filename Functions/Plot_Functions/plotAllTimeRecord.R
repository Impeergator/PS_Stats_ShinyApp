########################
### All-Time Records ###
########################



plotAllTimeRecord <- function(lookuptable,
                              plottitlesize = 24,
                              plotheight = 10,
                              plotwidth = 10
) {
  
  ##################
  ### Regular Season
  ##################
  
  reslist <- list(h2hrs = NULL,
                  h2hps = NULL,
                  atrrs = NULL,
                  atrps = NULL)
  
  for (ph in unique(lookuptable$phase)) {
    
    lt <- data.table::copy(lookuptable)
    lt <- lt[phase == ph]
    ph_nice <- ifelse(ph == "RS", "Regular Season", "Playoffs")
    
    n_teams <- length(unique(lt$player))
    namen <- sort(unique(lt$player))
    
    head2head <- matrix(nrow = n_teams, ncol = n_teams)
    
    for (j in 1:n_teams) {
      
      spieler_col <- namen[j]
      
      for (k in c(1:n_teams)[-j]) {
        
        opp <- namen[k]
        wins <- lt[player == spieler_col & opponent == opp & wlt == "W", .N]
        losses <- lt[player == spieler_col & opponent == opp & wlt == "L", .N]
        ties <- lt[player == spieler_col & opponent == opp & wlt == "T", .N]
        
        record <- paste0(wins, "-", losses, "-", ties)
        
        if (ties == 0) {
          record <- paste0(wins, "-", losses)
        }
        
        head2head[j, k] <- record
      }
      
    } 
    
    colnames(head2head) <- rownames(head2head) <- namen
    head2head <- as.data.frame(ifelse(is.na(head2head), "X", head2head))
    
    temp <- ifelse(unlist(c(head2head[, namen])) == "X", "X-X", unlist(c(head2head[, namen])))
    temp <- strsplit(temp, "-")
    
    for(i in 1:length(temp)) {
      
      if(is.na(temp[[i]][3])) {
        temp[[i]][3] <- "0"
      }
      
    }
    
    tempdf <- do.call(cbind.data.frame, temp)
    Wins <- as.numeric(unlist(c(tempdf[2, ])))
    Losses <- as.numeric(unlist(c(tempdf[1, ])))
    Ties <- as.numeric(unlist(c(tempdf[3, ])))
    
    h2hwinperc <- (Wins + 0.5*Ties) / rowSums(cbind(Wins, Losses, Ties), na.rm = TRUE)
    
    df <- data.table(x = rep(namen, each = n_teams), y = rep(namen, n_teams), Wins = Wins, Losses = Losses, Ties = Ties, WinPercH2H = h2hwinperc)
    
    df[x == y, Ties := NA]
    df[x != y, txt := ifelse(Ties == 0, paste0(Wins, "-", Losses), paste0(Wins, "-", Losses, "-", Ties))]
    df[txt == "0-0" | is.na(txt), txt := NA]
    df[x == y, txt := y]
    df$facx <- rep(1:n_teams, each = n_teams)
    df$facy <- rep(1:n_teams, n_teams)
    Opponent <- df$y
    
    ueber <- glue("Head 2 Head Records\n{ph_nice}\n{min(lt$year)}-{max(lt$year)}")
    
    pp <- ggplot(df, aes(y = facx, x = facy, fill = WinPercH2H, Wins = Wins, Losses = Losses, Ties = Ties, Opponent = Opponent)) + 
      geom_tile() + 
      labs(x = "", y = "", title = ueber) + 
      scale_fill_gradient2(low = "red", mid = "yellow", high = "green", midpoint = 0.5, na.value = "#DBDADB") + 
      geom_text(label = ifelse(is.na(df$WinPercH2H), "", formatC(round(df$WinPercH2H, 3), format = "f", digits = 3)), size = 5, vjust = 2.5) + 
      geom_text(label = df$txt, size = 8) + 
      theme(legend.position = "none",
            axis.text = element_blank(),
            axis.title = element_text(size = 18),
            plot.title = element_text(size = plottitlesize, hjust = 0.5, face = "bold"),
            axis.ticks = element_blank(),
            panel.grid = element_blank()
      ) +
      scale_y_reverse(expand = c(0,0)) + 
      scale_x_continuous(expand = c(0,0)) +
      geom_vline(xintercept = seq(from = 1.5, to = n_teams-0.5, by = 1)) + 
      geom_hline(yintercept = seq(from = 1.5, to = n_teams-0.5, by = 1))
    
    if (ph == "RS") {
      reslist[["h2hrs"]] <- pp
    } else if (ph == "PS") {
      reslist[["h2hps"]] <- pp
    }
    
    
    p_interactive <- ggplotly(pp, tooltip = c("Opponent", "Wins", "Losses", "Ties"))
    
    df <- data.table::copy(lookuptable)
    df <- df[phase == ph]
    alltimerecord <- df[, .(Wins = sum(wlt == "W", na.rm = TRUE), Losses = sum(wlt == "L", na.rm = TRUE), Ties = sum(wlt == "T", na.rm = TRUE)), "player"]
    alltimerecord[, WLT := ifelse(Ties == 0, paste0(Wins, "-", Losses), paste0(Wins, "-", Losses, "-", Ties))]
    alltimerecord[, Win.Perc := round((Wins + 0.5*Ties) / (Wins + Losses + Ties), 3)]
    
    alltimerecord$col <- ifelse(alltimerecord$Win.Perc > 0.5, "g", ifelse(alltimerecord$Win.Perc < 0.5, "r", "y"))
    
    ueber <- glue("All Time Winning Percentage\n{ph_nice}\n{min(lt$year)}-{max(lt$year)}")
    pp <- ggplot(alltimerecord, aes(x = reorder(player, -Win.Perc), y = Win.Perc, fill = col)) + geom_bar(stat = "identity", color = "black") +
      scale_fill_manual(values = c("g" = "green", "r" = "red", "y" = "yellow")) + 
      geom_text(aes(label=WLT, y = ifelse(Win.Perc == 0, 
                                          0.06,
                                          Win.Perc + 0.015)), size = 6.5) + 
      geom_text(aes(label=formatC(Win.Perc, format = "f", digits = 3), 
                    y = ifelse(Win.Perc == 0, 
                               0.04,
                               Win.Perc - 0.015)), size = 6)  + 
      theme(panel.grid = element_blank(),
            axis.text.x = element_text(size = 20),
            axis.text.y = element_blank(),
            axis.title = element_blank(),
            #axis.ticks = element_text(),
            legend.position = "none",
            plot.title = element_text(size = plottitlesize, hjust = 0.5, face = "bold"),
            plot.subtitle = element_text(hjust = 0.5)) + 
      labs(title = ueber)
    
    if (ph == "RS") {
      reslist[["atrrs"]] <- pp
    } else if (ph == "PS") {
      reslist[["atrps"]] <- pp
    }
    
  }
  
  reslist
}