library(usedist)
library(mappeR)
library(stringr)
library(RCy3)

files = sapply(1:3, function(count) paste0("atp_matches_", 2025 - count, ".csv"))
tennises = lapply(files, function(filename) read.csv(filename))
tennis = rbind(tennises)

lapply(1:length(tennises), function(dataset) tennis[(nrow(tennis) + 1):(nrow(tennis) + length(tennises[dataset])), ] = dataset)
ballable_tennis = subset(tennis, select = -c(tourney_name,
                                             tourney_id,
                                             tourney_level,
                                             draw_size,
                                             tourney_date,
                                             match_num,
                                             winner_id,
                                             winner_seed,
                                             winner_entry,
                                             winner_name,
                                             winner_ioc,
                                             loser_id,
                                             loser_seed,
                                             loser_entry,
                                             loser_ioc,
                                             loser_name,
                                             round,
                                             minutes,
                                             winner_rank,
                                             winner_rank_points,
                                             loser_rank,
                                             loser_rank_points,
                                             winner_ht,
                                             loser_ht,
                                             winner_age,
                                             loser_age,
                                             winner_hand,
                                             loser_hand,
                                             surface))

ballable_tennis = na.omit(ballable_tennis)
# ballable_tennis$surface = sapply(ballable_tennis$surface, function(surface) switch(surface, "Grass" = 2, "Hard" = 1, "Clay" = 0))
# ballable_tennis$winner_hand = as.numeric(unlist(sapply(ballable_tennis$winner_hand, function(hand) switch(hand, "R" = 1, "L" = 0)), use.names = FALSE))
# ballable_tennis$loser_hand = sapply(ballable_tennis$loser_hand, function(hand) switch(hand, "R" = 1, "L" = 0))
ballable_tennis$score = sapply(sapply(str_extract_all(ballable_tennis$score, "[0-9]+"), as.numeric), sum)
# ballable_tennis = data.frame(mapply(function(col, num) col/num, ballable_tennis, apply(ballable_tennis, 2, max)))
row.names(ballable_tennis) = match_ids
tennis_distance = dist(ballable_tennis, method = "manhattan")
ballable_tennis$match_id = match_ids

tennis_ballmapper = create_ball_mapper_object(ballable_tennis, tennis_distance, 100)
tennis$games_played = sapply(sapply(str_extract_all(tennis$score, "[0-9]+"), as.numeric), sum)

tennis_balls = lapply(tennis_ballmapper[[1]]$data, function(x) tennis[unlist(strsplit(x, ", ")),])
tennis_ballmapper[[1]]$surfaces = sapply(tennis_balls, function(x) tennis[x$match_id, "surface"])
tennis_ballmapper[[1]]$mean_winner_age = sapply(tennis_balls, function(x) mean(tennis[x$match_id, "winner_age"]))
tennis_ballmapper[[1]]$mean_loser_age = sapply(tennis_balls, function(x) mean(tennis[x$match_id, "loser_age"]))
tennis_ballmapper[[1]]$winners = sapply(tennis_balls, function(x) unique(tennis[x$match_id, "winner_name"]))
tennis_ballmapper[[1]]$losers = sapply(tennis_balls, function(x) unique(tennis[x$match_id, "loser_name"]))
tennis_ballmapper[[1]]$mean_minutes = sapply(tennis_balls, function(x) mean(tennis[x$match_id, "minutes"]))
tennis_ballmapper[[1]]$mean_games_played = sapply(tennis_balls, function(x) mean(tennis[x$match_id, "games_played"]))
tennis_ballmapper[[1]]$tourney_names = sapply(tennis_balls, function(x) tennis[x$match_id, "tourney_name"])

createNetworkFromDataFrames(tennis_ballmapper[[1]], tennis_ballmapper[[2]])
