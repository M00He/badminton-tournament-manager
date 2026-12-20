# Regressionstests zu den im Code-Review gefundenen Logikfehlern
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

test_that("Planner: keine Runde braucht mehr Spieler als vorhanden", {
  for (f in 1:5) for (p in 5:20) for (o in plan_options(p, f))
    expect_lte(max(o$field_sequence) * 4L, p)
})

test_that("Planner: ab 5 Spielern ist die vorgeschlagene Laenge nach manueller Runde 1 planbar", {
  for (f in 1:5) for (p in 5:20) {
    d <- default_plan_rounds(p, f)
    expect_false(is.na(d), info = paste(p, f))
    s <- mk_plan(p, f)
    s <- play_round(s, pairs_in_order(seq_len(p), s$settings$plan_field_sequence[1]))
    sched <- generate_schedule(seq_len(p), s$settings$plan_field_sequence,
                               locked_rounds = played_rounds_as_plan(s))
    expect_false(is.null(sched), info = paste(p, f))
    if (!is.null(sched)) expect_true(verify_schedule(sched, seq_len(p))$ok, info = paste(p, f))
  }
})

test_that("Setup: Entfernen ist im laufenden Turnier gesperrt, davor erlaubt", {
  rv <- reactiveVal(mk_plan(8, 2))
  testServer(module_setup_server, args = list(state_rv = rv), {
    session$setInputs(remove_player = 8)
    expect_equal(nrow(ts_active_players(rv())), 8L)
  })
  rv2 <- reactiveVal(mk_players(8))
  testServer(module_setup_server, args = list(state_rv = rv2), {
    session$setInputs(remove_player = 8)
    expect_equal(nrow(ts_active_players(rv2())), 7L)
  })
})

test_that("Planner: unbekannter Spieler in gespielter Runde -> NULL statt Abbruch", {
  s <- mk_plan(8, 2)
  s <- play_round(s, pairs_in_order(1:8, 2))
  s <- ts_set_player_active(s, 8L, FALSE)        # Altstand aus einer frueheren App-Version
  expect_null(plan_remaining_rounds(s, n_candidates = 2L))
})

test_that("Bearbeiten-Auswahl enthaelt ausgeschiedene Spieler des Spiels", {
  s <- ts_start_tournament(mk_players(9), 3L, 2L, "single_15")
  s <- play_round(s, pairs_in_order(c(9L, 2:8), 2))
  s <- ts_remove_player(s, 9L)
  expect_false("9" %in% player_choices(s))
  ch <- player_choices(s, c(9L, 2L, 3L, 4L))
  expect_true("9" %in% ch)
  expect_equal(names(ch)[ch == "9"], "Spieler 9 (ausgeschieden)")
  expect_equal(anyDuplicated(ch), 0L)
})

test_that("Spieltag: jedes Feld ist ein eigener Output", {
  s <- ts_start_tournament(mk_players(8), 3L, 2L, "single_15")
  rv <- reactiveVal(ts_set_round_games(s, 1L, pairs_in_order(1:8, 2)))
  testServer(module_matchday_server, args = list(state_rv = rv), {
    session$flushReact()
    expect_false(grepl("t1s1_", output$fields$html))     # Container ohne Eingabefelder
    expect_match(output$game_1$html, "t1s1_1")
    session$setInputs(t1s1_1 = 15, t2s1_1 = 7)
    session$setInputs(save_game = 1)
    expect_equal(rv()$games$t1_set1, c(15L, NA))
    expect_match(output$game_1$html, 'value="15"')
  })
})

test_that("Spieltag: ungueltiges Ergebnis speichert auch die geaenderte Paarung nicht", {
  s <- ts_start_tournament(mk_players(8), 3L, 2L, "single_15")
  rv <- reactiveVal(ts_set_round_games(s, 1L, pairs_in_order(1:8, 2)))
  testServer(module_matchday_server, args = list(state_rv = rv), {
    session$setInputs(p_t1p1_1 = "1", p_t1p2_1 = "3", p_t2p1_1 = "2", p_t2p2_1 = "4",
                      t1s1_1 = 9, t2s1_1 = 7)
    session$setInputs(save_game = 1)
    expect_equal(rv()$games$t1_p2[1], 2L)
    expect_true(is.na(rv()$games$t1_set1[1]))
  })
})

test_that("Austritt vor Runde 1: Garantien gelten trotz manueller Runde 1", {
  for (n in c(9L, 13L, 15L)) {
    rv <- reactiveVal(mk_plan(n, n %/% 4L))
    testServer(module_matchday_server, args = list(state_rv = rv), {
      session$setInputs(leave_player = as.character(n)); session$setInputs(confirm_leave = 1)
    })
    s <- isolate(rv())
    expect_equal(s$settings$schedule_mode, "plan", info = n)
    ids <- ts_active_players(s)$player_id
    s <- play_round(s, pairs_in_order(ids, s$settings$plan_field_sequence[1]))
    while (s$status == "running") {
      d <- plan_next_round_pairings(s, n_candidates = 5L)
      expect_false(is.null(d), info = n)
      if (is.null(d)) break
      s <- play_round(s, d$pairings)
    }
    v <- verify_schedule(played_rounds_as_plan(s), ids)
    expect_true(v$ok, info = paste(n, paste(v$partner_repeats, collapse = " ")))
  }
})

test_that("Best of 3: unmoegliche Satzfolgen werden abgelehnt", {
  ok <- function(a, b) validate_best_of_3(a, b, "best_of_3_11")$valid
  expect_false(ok(c(11L, 11L, 5L), c(5L, 5L, 11L)))      # dritter Satz nach 2:0
  expect_false(ok(c(11L, NA, 11L), c(5L, NA, 5L)))       # Satz 2 fehlt
  expect_false(ok(c(11L, 11L, 9L), c(5L, 5L, NA)))       # Satz 3 halb ausgefuellt
  expect_false(ok(c(11L, 11L, NA), c(-5L, 3L, NA)))      # negative Punkte
  expect_true(ok(c(11L, 11L, NA), c(5L, 5L, NA)))
  expect_true(ok(c(11L, 5L, 11L), c(5L, 11L, 9L)))
})
