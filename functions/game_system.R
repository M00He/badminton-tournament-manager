# Spielsysteme & Ergebnis-Validierung

get_game_system_info <- function(system_type) {
  systems <- list(
    best_of_3_11 = list(name = "Zwei Gewinnsätze bis 11",
      description = "Best of 3, Sätze bis 11 (Sieger ab 11, Verlängerung möglich)",
      min_points = 11L, is_best_of_3 = TRUE),
    single_15 = list(name = "Ein Satz bis 15",
      description = "Ein Satz bis 15 (Sieger ab 15, Verlängerung möglich)",
      min_points = 15L, is_best_of_3 = FALSE),
    single_21 = list(name = "Ein Satz bis 21",
      description = "Ein Satz bis 21 (Sieger ab 21, Verlängerung möglich)",
      min_points = 21L, is_best_of_3 = FALSE),
    single_30 = list(name = "Ein Satz bis 30",
      description = "Ein Satz bis 30 (Sieger ab 30, Verlängerung möglich)",
      min_points = 30L, is_best_of_3 = FALSE)
  )
  systems[[system_type]]
}

format_game_system <- function(system_type) {
  info <- get_game_system_info(system_type)
  if (is.null(info)) "Unbekanntes System" else info$description
}

sets_won_from_scores <- function(t1_sets, t2_sets) {
  t1 <- 0L; t2 <- 0L
  for (i in seq_along(t1_sets)) {
    a <- t1_sets[i]; b <- t2_sets[i]
    if (is.na(a) || is.na(b)) next
    if (a > b) t1 <- t1 + 1L else if (b > a) t2 <- t2 + 1L
  }
  c(t1, t2)
}

.valid_set_score <- function(hi, lo, info) {
  # Hausregel: der Sieger muss das Ziel (min_points) ERREICHEN und vorn liegen
  # (hi > lo stellt der Aufrufer sicher). Kein 2-Punkte-Mindestabstand, kein Deckel —
  # eine Verlängerung (z. B. 15:14, 17:16, 21:20) ist erlaubt.
  hi >= info$min_points
}

validate_single_set <- function(points1, points2, system_type) {
  info <- get_game_system_info(system_type)
  if (is.null(info)) return(list(valid = FALSE, message = "Unbekanntes Spielsystem."))
  if (is.na(points1) || is.na(points2) || points1 < 0 || points2 < 0)
    return(list(valid = FALSE, message = "Punkte müssen nicht-negativ sein."))
  if (points1 == points2)
    return(list(valid = FALSE, message = "Es muss einen Gewinner geben."))
  hi <- max(points1, points2); lo <- min(points1, points2)
  if (!.valid_set_score(hi, lo, info))
    return(list(valid = FALSE,
                message = paste0("Der Gewinner muss mindestens ", info$min_points, " Punkte erreichen.")))
  list(valid = TRUE, message = "")
}

validate_best_of_3 <- function(t1_sets, t2_sets, system_type) {
  info <- get_game_system_info(system_type)
  if (is.null(info) || !info$is_best_of_3)
    return(list(valid = FALSE, message = "Kein Best-of-3-System."))
  if (any(c(t1_sets, t2_sets) < 0, na.rm = TRUE))
    return(list(valid = FALSE, message = "Punkte müssen nicht-negativ sein."))
  if (any(is.na(t1_sets) != is.na(t2_sets)))
    return(list(valid = FALSE, message = "Ein Satz ist nur für ein Team ausgefüllt."))
  played <- which(!is.na(t1_sets) & !is.na(t2_sets))
  if (length(played) < 2)
    return(list(valid = FALSE, message = "Mindestens 2 gespielte Sätze nötig."))
  if (!all(played == seq_along(played)))
    return(list(valid = FALSE, message = "Sätze bitte der Reihe nach ausfüllen."))
  for (i in played) {
    if (t1_sets[i] == t2_sets[i])
      return(list(valid = FALSE, message = "Ein Satz braucht einen Gewinner."))
    hi <- max(t1_sets[i], t2_sets[i]); lo <- min(t1_sets[i], t2_sets[i])
    if (!.valid_set_score(hi, lo, info))
      return(list(valid = FALSE, message = paste("Satz", i, "verletzt die Regeln.")))
  }
  if (length(played) > 2 && max(sets_won_from_scores(t1_sets[1:2], t2_sets[1:2])) == 2L)
    return(list(valid = FALSE, message = "Nach 2:0 wird kein dritter Satz gespielt."))
  sets <- sets_won_from_scores(t1_sets, t2_sets)
  if (max(sets) != 2L)
    return(list(valid = FALSE, message = "Der Gewinner muss genau 2 Sätze haben."))
  if (min(sets) > 1L)
    return(list(valid = FALSE, message = "Der Verlierer kann maximal 1 Satz haben."))
  list(valid = TRUE, message = "")
}
