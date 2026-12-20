# Regressionstests zu den Randfaellen aus der zweiten Pruefrunde
for (f in list.files("../../functions", pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
for (f in list.files("../../modules", pattern = "[.]R$", full.names = TRUE)) source(f, encoding = "UTF-8")
library(shiny)
library(bslib)

mk_players <- function(n) {
  s <- new_tournament_state(name = "T")
  for (i in seq_len(n)) s <- ts_add_player(s, paste("Spieler", i), if (i %% 2) "m" else "w")
  s
}
mk_plan <- function(n, f, rounds = default_plan_rounds(n, f)) {
  ts_start_tournament(mk_players(n), rounds, f, "single_15", schedule_mode = "plan",
                      plan_field_sequence = field_sequence_for(n, f, rounds))
}
pairs_in_order <- function(ids, f) lapply(seq_len(f), function(k)
  list(field = k, team1 = ids[4 * k - 3:2], team2 = ids[4 * k - 1:0]))
play_round <- function(s, pairings) {
  r <- s$current_round
  s <- ts_set_round_games(s, r, pairings)
  for (g in s$games$game_id[s$games$round == r]) s <- ts_save_result(s, g, 15L, 7L)
  ts_advance_round(ts_lock_round(s, r))
}
partner_keys <- function(g) c(paste(pmin(g$t1_p1, g$t1_p2), pmax(g$t1_p1, g$t1_p2)),
                              paste(pmin(g$t2_p1, g$t2_p2), pmax(g$t2_p1, g$t2_p2)))
# Plan-Turnier (10 Spieler, 2 Felder), in dem Spieler 10 nach Runde 1 ausscheidet
after_dropout <- function() {
  s <- mk_plan(10L, 2L)
  rv <- reactiveVal(play_round(s, pairs_in_order(1:10, s$settings$plan_field_sequence[1])))
  testServer(module_matchday_server, args = list(state_rv = rv), {
    session$setInputs(leave_player = "10"); session$setInputs(confirm_leave = 1)
  })
  isolate(rv())
}

test_that("Nachzuegler nach einem Austritt bekommt Spiele", {
  s <- after_dropout()
  expect_true(isTRUE(s$settings$plan_dropout))
  s <- ts_add_player(s, "Neu", "m")
  expect_null(plan_remaining_rounds(s))                  # gespeicherter Plan passt nicht mehr
  rv <- reactiveVal(s)
  testServer(module_matchday_server, args = list(state_rv = rv), {
    session$setInputs(preview = 1)                       # Wechsel auf rundenweise
    expect_equal(rv()$settings$schedule_mode, "round_by_round")
    session$setInputs(preview = 2)
    session$setInputs(accept = 1)
    g <- rv()$games[rv()$games$round == 2L, ]
    new_id <- rv()$players$player_id[rv()$players$name == "Neu"]
    expect_true(new_id %in% c(g$t1_p1, g$t1_p2, g$t2_p1, g$t2_p2))
  })
})

test_that("'Anders planen' nach Austritt: andere Begegnungen, gleiche Teams und Pausen", {
  s <- after_dropout()
  teams <- function(p) sort(unlist(lapply(p, function(x)
    c(paste(sort(x$team1), collapse = "-"), paste(sort(x$team2), collapse = "-")))))
  base <- plan_next_round_pairings(s, seed = 1L)
  alts <- lapply(2:12, function(sd) plan_next_round_pairings(s, seed = sd))
  for (a in alts) { expect_equal(teams(a$pairings), teams(base$pairings)); expect_equal(a$byes, base$byes) }
  expect_true(any(vapply(alts, function(a)
    !identical(matchup_key(a$pairings), matchup_key(base$pairings)), logical(1))))
  rv <- reactiveVal(s)
  testServer(module_matchday_server, args = list(state_rv = rv), {
    session$setInputs(preview = 1); first <- matchup_key(preview_rv()$pairings)
    session$setInputs(reroll = 1)
    expect_false(identical(matchup_key(preview_rv()$pairings), first))
  })
})

test_that("'Anders planen' im normalen Voraus-Plan liefert eine andere Runde", {
  for (cfg in list(c(8L, 2L), c(10L, 2L), c(16L, 4L))) {
    s <- mk_plan(cfg[1], cfg[2])
    rv <- reactiveVal(play_round(s, pairs_in_order(seq_len(cfg[1]), s$settings$plan_field_sequence[1])))
    testServer(module_matchday_server, args = list(state_rv = rv), {
      session$setInputs(preview = 1)
      for (i in 1:3) {
        before <- matchup_key(preview_rv()$pairings)
        session$setInputs(reroll = i)
        expect_false(identical(matchup_key(preview_rv()$pairings), before), info = paste(cfg, collapse = "/"))
      }
    })
  }
})

test_that("Wechsel auf rundenweise verwirft den alten Vorschlag", {
  rv <- reactiveVal(after_dropout())
  testServer(module_matchday_server, args = list(state_rv = rv), {
    session$setInputs(preview = 1)
    expect_false(is.null(preview_rv()))
    rv(ts_add_player(rv(), "Neu", "m"))
    session$setInputs(preview = 2)
    expect_equal(rv()$settings$schedule_mode, "round_by_round")
    expect_null(preview_rv())
  })
})

test_that("Rangliste: abgelehntes Ergebnis speichert die Paarung nicht", {
  s <- ts_start_tournament(mk_players(8), 3L, 2L, "single_15")
  s <- play_round(s, pairs_in_order(1:8, 2))
  rv <- reactiveVal(s)
  testServer(module_ranking_server, args = list(state_rv = rv), {
    session$setInputs(edit_game = 1)
    session$setInputs(edit_p_t1p1 = "1", edit_p_t1p2 = "3", edit_p_t2p1 = "2", edit_p_t2p2 = "4",
                      edit_t1s1 = 9, edit_t2s1 = 7)
    session$setInputs(confirm_edit_game = 1)
    expect_identical(rv()$games, s$games)
    session$setInputs(edit_t1s1 = 15)
    session$setInputs(confirm_edit_game = 2)
    expect_equal(rv()$games$t1_p2[1], 3L)
    expect_equal(rv()$games$t1_set1[1], 15L)
  })
})

test_that("Sicherung: gueltiges JSON ohne Turnierstand wird abgelehnt", {
  for (j in c("{}", "[]", "5", '{"status":"running"}', '{"status":"x","current_round":1}',
              '{"status":"running","current_round":1,"settings":{}}'))
    expect_error(state_from_json(j), info = j)
  for (s in list(new_tournament_state(), mk_players(1), mk_plan(8, 2)))
    expect_equal(state_from_json(state_to_json(s))$players, s$players)
})

test_that("Start ohne gueltige Runden-/Felderzahl wird abgelehnt", {
  for (bad in list(NA, NULL, 0)) {
    expect_error(ts_start_tournament(mk_players(8), bad, 2L, "single_15"), "Runden")
    expect_error(ts_start_tournament(mk_players(8), 3L, bad, "single_15"), "Felder")
  }
})

test_that("Ausgeschiedener Spieler kann wieder aufgenommen werden", {
  s <- ts_start_tournament(mk_players(9), 3L, 2L, "single_15")
  s <- play_round(s, pairs_in_order(c(9L, 2:8), 2))
  s <- ts_remove_player(s, 9L)
  s <- ts_add_player(s, "Spieler 9", "m")
  expect_equal(nrow(s$players), 9L)                      # gleiche ID, Historie bleibt
  expect_true(9L %in% ts_active_players(s)$player_id)
  expect_error(ts_add_player(s, "Spieler 9", "m"), "existiert bereits")
})

test_that("Auslosung: Gewichte folgen der Prioritaeten-Reihenfolge der Spec", {
  f <- 10L
  expect_gt(.W_PARTNER, 2 * f * .W_BALANCE + 4 * f * .W_PREV + 2 * f * .W_TEAM + 4 * f * .W_OPP)
  expect_gt(.W_BALANCE, 4 * f * .W_PREV + 2 * f * .W_TEAM + 4 * f * .W_OPP)
  expect_gt(.W_PREV, 2 * f * .W_TEAM + 4 * f * .W_OPP)
  expect_gt(.W_TEAM, 4 * f * .W_OPP)
})

test_that("Auslosung: keine Partner-Wiederholung, solange eine andere Paarung moeglich ist", {
  # 8 Spieler, feste Staerke-Haelften: nach 4 Runden sind alle stark/schwach-Paare verbraucht
  s <- ts_start_tournament(mk_players(8), 6L, 2L, "single_15")
  for (r in 1:4) {
    weak <- 4L + (0:3 + r - 1L) %% 4L + 1L
    s <- ts_set_round_games(s, r, list(list(field = 1L, team1 = c(1L, weak[1]), team2 = c(2L, weak[2])),
                                       list(field = 2L, team1 = c(3L, weak[3]), team2 = c(4L, weak[4]))))
  }
  local_ranking <- create_ranking
  assign("create_ranking", function(games, player_ids, ...) data.frame(rank = 1:8, player_id = 1:8),
         envir = environment(generate_round_draw))
  on.exit(assign("create_ranking", local_ranking, envir = environment(generate_round_draw)))
  d <- generate_round_draw(s, 5L, seed = 1L)
  new <- unlist(lapply(d$pairings, function(p) c(paste(sort(p$team1), collapse = " "),
                                                 paste(sort(p$team2), collapse = " "))))
  expect_length(intersect(new, partner_keys(s$games)), 0L)
})

test_that("Auslosung: nutzt den gewaehlten Tiebreaker", {
  s <- ts_start_tournament(mk_players(8), 3L, 2L, "single_15", tiebreaker_order = "direct_first")
  calls <- new.env(); calls$used <- character(0); orig <- create_ranking
  env <- environment(generate_round_draw)
  assign("create_ranking", function(games, player_ids, tiebreaker_order = "diff_first") {
    calls$used <- c(calls$used, tiebreaker_order); orig(games, player_ids, tiebreaker_order)
  }, envir = env)
  on.exit(assign("create_ranking", orig, envir = env))
  generate_round_draw(s, 1L, n_candidates = 5L)
  expect_equal(unique(calls$used), "direct_first")
})

test_that("Lange Plaene sind bis zum Ende spielbar (16 Spieler, 13 und 15 Runden)", {
  for (rounds in c(13L, 15L)) {
    s <- mk_plan(16L, 4L, rounds)
    set.seed(rounds)
    s <- play_round(s, pairs_in_order(sample(16L), 4L))
    while (s$status == "running") {
      d <- plan_next_round_pairings(s, seed = s$current_round, n_candidates = 3L)
      expect_false(is.null(d), info = paste(rounds, s$current_round))
      if (is.null(d)) break
      s <- play_round(s, d$pairings)
    }
    expect_true(verify_schedule(played_rounds_as_plan(s), 1:16)$ok, info = rounds)
  }
})

test_that("Austritt vor Runde 1 bei langem Plan: neuer Plan ist nach Runde 1 fortsetzbar", {
  for (rounds in c(11L, 15L)) {
    s <- ts_remove_player(mk_plan(16L, 4L, rounds), 16L)
    r <- replan_after_dropout(s)
    expect_false(is.null(r))
    s$settings$plan_field_sequence <- r$field_sequence
    s$settings$num_rounds <- r$num_rounds
    set.seed(rounds)
    s <- play_round(s, pairs_in_order(sample(15L), r$field_sequence[1]))
    expect_false(is.null(plan_next_round_pairings(s, n_candidates = 1L)), info = rounds)
  }
})

test_that("Spieltag: neuer Spieler waehrend einer Runde zeichnet die Felder nicht neu", {
  s <- ts_start_tournament(mk_players(8), 3L, 2L, "single_15")
  rv <- reactiveVal(ts_set_round_games(s, 1L, pairs_in_order(1:8, 2)))
  testServer(module_matchday_server, args = list(state_rv = rv), {
    session$flushReact()
    before <- output$game_1$html
    rv(ts_add_player(rv(), "Neu", "m"))
    session$flushReact()
    expect_identical(output$game_1$html, before)
  })
})
