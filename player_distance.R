tennis = read.csv("atp_matches_2024.csv")
tennis$match_id = row.names(tennis)
ballable_tennis = subset(tennis, select = -c(tourney_name,
                                             tourney_id,
                                             tourney_level,
                                             draw_size,
                                             tourney_date,
                                             match_num,
                                             winner_id,
                                             winner_seed,
                                             winner_entry,
                                             winner_ioc,
                                             loser_id,
                                             loser_seed,
                                             loser_entry,
                                             loser_ioc,
                                             round,
                                             minutes,
                                             winner_rank,
                                             winner_rank_points,
                                             loser_rank,
                                             loser_rank_points,
                                             surface,
                                             winner_name,
                                             winner_hand,
                                             loser_name,
                                             score,
                                             match_id))

get_player_matches <- function(player) {
  return(ballable_tennis[player == ballable_tennis$winner_name | player == ballable_tennis$loser_name,])
}

players = as.data.frame(t(sapply(unique(c(ballable_tennis$winner_name, ballable_tennis$loser_name)), get_player_matches)))
