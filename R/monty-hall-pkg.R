#' Create a new Monty Hall Problem game.
#'
#' @description Generates a new game with two goats and one car behind three doors.
#' @return A length-3 character vector containing two "goat" and one "car".
#' @examples
#' set.seed(123)
#' create_game()
#' @export
create_game <- function()
{
  sample(c("goat", "goat", "car"), size = 3, replace = FALSE)
}

#' Select a door.
#'
#' @description Randomly selects one of three doors (1, 2, or 3).
#' @return An integer (1, 2, or 3).
#' @examples
#' set.seed(123)
#' select_door()
#' @export
select_door <- function()
{
  sample(c(1, 2, 3), size = 1)
}

#' Open a goat door.
#'
#' @description The host opens a door revealing a goat, never the chosen door and never the car.
#' @param game A length-3 character vector created by \code{create_game()}.
#' @param a.pick An integer 1-3 indicating the contestant's initial door selection.
#' @return An integer 1-3 indicating the door opened by the host.
#' @examples
#' set.seed(123)
#' g <- create_game()
#' p <- select_door()
#' open_goat_door(g, p)
#' @export
open_goat_door <- function(game, a.pick)
{
  doors <- c(1, 2, 3)

  if (game[a.pick] == "car") {
    goat.doors <- doors[game != "car"]
    opened.door <- sample(goat.doors, size = 1)
  } else {
    opened.door <- doors[game != "car" & doors != a.pick]
  }

  opened.door
}

#' Stay with or switch doors.
#'
#' @description Returns the final door choice after staying or switching.
#' @param stay Logical. If TRUE, keep the original selection. If FALSE, switch doors.
#' @param opened.door Integer 1-3. The door opened by the host.
#' @param a.pick Integer 1-3. The contestant's original choice.
#' @return An integer 1-3 representing the final door selection.
#' @examples
#' change_door(TRUE, opened.door = 3, a.pick = 1)
#' change_door(FALSE, opened.door = 3, a.pick = 1)
#' @export
change_door <- function(stay = TRUE, opened.door, a.pick)
{
  doors <- c(1, 2, 3)

  if (stay) {
    final.pick <- a.pick
  } else {
    final.pick <- doors[doors != opened.door & doors != a.pick]
  }

  final.pick
}

#' Determine whether the contestant wins.
#'
#' @description Plays one round for a given strategy and returns WIN/LOSE.
#' @param game A length-3 character vector created by \code{create_game()}.
#' @param strategy Character string, either "stay" or "switch".
#' @return A character string: "WIN" or "LOSE".
#' @examples
#' set.seed(42)
#' g <- create_game()
#' determine_winner(g, "stay")
#' determine_winner(g, "switch")
#' @export
determine_winner <- function(game, strategy)
{
  if (!is.character(strategy) || length(strategy) != 1) {
    stop('strategy must be a single character value: "stay" or "switch".')
  }

  strategy <- tolower(strategy)
  if (!strategy %in% c("stay", "switch")) {
    stop('strategy must be either "stay" or "switch".')
  }

  first.pick <- select_door()
  opened <- open_goat_door(game, first.pick)
  final.pick <- change_door(stay = (strategy == "stay"), opened.door = opened, a.pick = first.pick)

  if (game[final.pick] == "car") "WIN" else "LOSE"
}

#' Play one Monty Hall game for both strategies.
#'
#' @description Creates a game and returns outcomes for stay and switch.
#' @return A data.frame with columns \code{strategy} and \code{outcome}.
#' @examples
#' set.seed(123)
#' play_game()
#' @export
play_game <- function()
{
  game <- create_game()

  data.frame(
    strategy = c("stay", "switch"),
    outcome = c(determine_winner(game, "stay"),
                determine_winner(game, "switch")),
    stringsAsFactors = FALSE
  )
}

#' Play many Monty Hall games.
#'
#' @description Repeats \code{play_game()} \code{n} times and stacks results.
#' @param n Integer. Number of games to simulate.
#' @return A data.frame with 2*n rows and columns \code{strategy} and \code{outcome}.
#' @examples
#' set.seed(123)
#' head(play_n_games(10))
#' @export
play_n_games <- function(n = 100)
{
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n <= 0) {
    stop("n must be a single positive number.")
  }
  n <- as.integer(n)

  results <- lapply(seq_len(n), function(i) play_game())
  out <- do.call(rbind, results)
  rownames(out) <- NULL
  out
}
