#' @title
#'   Create a new Monty Hall Problem game.
#'
#' @description
#'   `create_game()` generates a new game that consists of two doors 
#'   with goats behind them, and one with a car.
#'
#' @details
#'   The game setup replicates the game on the TV show "Let's
#'   Make a Deal" where there are three doors for a contestant
#'   to choose from, one of which has a car behind it and two 
#'   have goats. The contestant selects a door, then the host
#'   opens a door to reveal a goat, and then the contestant is
#'   given an opportunity to stay with their original selection
#'   or switch to the other unopened door. There was a famous 
#'   debate about whether it was optimal to stay or switch when
#'   given the option to switch, so this simulation was created
#'   to test both strategies. 
#'
#' @param ... no arguments are used by the function.
#' 
#' @return The function returns a length 3 character vector
#'   indicating the positions of goats and the car.
#'
#' @examples
#'   create_game()
#'
#' @export
create_game <- function()
{
  a.game <- sample( x=c("goat","goat","car"), size=3, replace=F )
  return( a.game )
} 



#' @title
#'   Select a door in the Monty Hall game.
#'
#' @description
#'   `select_door()` randomly selects one of three doors for the contestant.
#'
#' @details
#'   The contestant makes an initial selection from three doors without knowing
#'   what is behind any of them. This function simulates that random selection.
#'
#' @param ... no arguments are used by the function.
#' 
#' @return The function returns a number (1, 2, or 3) representing the selected door.
#'
#' @examples
#'   select_door()
#'
#' @export
select_door <- function( )
{
  doors <- c(1,2,3) 
  a.pick <- sample( doors, size=1 )
  return( a.pick )  # number between 1 and 3
}



#' @title
#'   Open a door to reveal a goat.
#'
#' @description
#'   `open_goat_door()` opens one of the doors that has a goat behind it,
#'   following the rules of the Monty Hall game.
#'
#' @details
#'   The host will always open a door with a goat behind it. If the contestant
#'   selected the car, the host randomly chooses one of the two goat doors.
#'   If the contestant selected a goat, the host opens the other goat door.
#'
#' @param game A character vector of length 3 representing what is behind each door
#'   ("goat" or "car").
#' @param a.pick A number (1, 2, or 3) representing the contestant's initial door selection.
#' 
#' @return The function returns a number (1, 2, or 3) representing which door the host opened.
#'
#' @examples
#'   game <- create_game()
#'   my.pick <- select_door()
#'   open_goat_door(game, my.pick)
#'
#' @export
open_goat_door <- function( game, a.pick )
{
  doors <- c(1,2,3)
  # if contestant selected car,
  # randomly select one of two goats 
  if( game[ a.pick ] == "car" )
  { 
    goat.doors <- doors[ game != "car" ] 
    opened.door <- sample( goat.doors, size=1 )
  }
  if( game[ a.pick ] == "goat" )
  { 
    opened.door <- doors[ game != "car" & doors != a.pick ] 
  }
  return( opened.door ) # number between 1 and 3
}



#' @title
#'   Decide whether to stay with initial choice or switch doors.
#'
#' @description
#'   `change_door()` determines the contestant's final door selection based on
#'   whether they choose to stay with their original pick or switch.
#'
#' @details
#'   After the host opens a goat door, the contestant can either stay with their
#'   original selection or switch to the remaining unopened door. This function
#'   returns the final selection based on the strategy chosen.
#'
#' @param stay A logical value (TRUE or FALSE). If TRUE, contestant stays with original
#'   choice. If FALSE, contestant switches to the other unopened door.
#' @param opened.door A number (1, 2, or 3) representing which door the host opened.
#' @param a.pick A number (1, 2, or 3) representing the contestant's initial selection.
#' 
#' @return The function returns a number (1, 2, or 3) representing the contestant's
#'   final door selection.
#'
#' @examples
#'   opened.door <- 2
#'   my.initial.pick <- 1
#'   change_door(stay = TRUE, opened.door, my.initial.pick)
#'   change_door(stay = FALSE, opened.door, my.initial.pick)
#'
#' @export
change_door <- function( stay=T, opened.door, a.pick )
{
  doors <- c(1,2,3) 
  
  if( stay )
  {
    final.pick <- a.pick
  }
  if( ! stay )
  {
    final.pick <- doors[ doors != opened.door & doors != a.pick ] 
  }
  
  return( final.pick )  # number between 1 and 3
}



#' @title
#'   Determine if the contestant won or lost.
#'
#' @description
#'   `determine_winner()` checks the contestant's final door selection to see
#'   if they won the car or got a goat.
#'
#' @details
#'   After the contestant makes their final selection, this function reveals
#'   what was behind that door and returns whether they won or lost.
#'
#' @param final.pick A number (1, 2, or 3) representing the contestant's final door choice.
#' @param game A character vector of length 3 showing what is behind each door.
#' 
#' @return The function returns "WIN" if the final pick has a car, or "LOSE" if it has a goat.
#'
#' @examples
#'   game <- create_game()
#'   my.final.pick <- 2
#'   determine_winner(my.final.pick, game)
#'
#' @export
determine_winner <- function( final.pick, game )
{
  if( game[ final.pick ] == "car" )
  {
    return( "WIN" )
  }
  if( game[ final.pick ] == "goat" )
  {
    return( "LOSE" )
  }
}



#' @title
#'   Play one complete round of the Monty Hall game.
#'
#' @description
#'   `play_game()` simulates one complete game, testing both the "stay" and
#'   "switch" strategies to compare outcomes.
#'
#' @details
#'   This function runs through an entire game sequence: creates a game, contestant
#'   selects a door, host opens a goat door, then plays out both strategies
#'   (staying and switching) to see which would have won.
#'
#' @param ... no arguments are used by the function.
#' 
#' @return The function returns a data frame with two rows (one for each strategy)
#'   and two columns: strategy ("stay" or "switch") and outcome ("WIN" or "LOSE").
#'
#' @examples
#'   play_game()
#'
#' @export
play_game <- function( )
{
  new.game <- create_game()
  first.pick <- select_door()
  opened.door <- open_goat_door( new.game, first.pick )
  
  final.pick.stay <- change_door( stay=T, opened.door, first.pick )
  final.pick.switch <- change_door( stay=F, opened.door, first.pick )
  
  outcome.stay <- determine_winner( final.pick.stay, new.game  )
  outcome.switch <- determine_winner( final.pick.switch, new.game )
  
  strategy <- c("stay","switch")
  outcome <- c(outcome.stay,outcome.switch)
  game.results <- data.frame( strategy, outcome,
                              stringsAsFactors=F )
  return( game.results )
}



#' @title
#'   Play multiple rounds of the Monty Hall game.
#'
#' @description
#'   `play_n_games()` simulates multiple games and calculates the win rate
#'   for both "stay" and "switch" strategies.
#'
#' @details
#'   This function runs the game n times and compiles results to show the
#'   proportion of wins for each strategy, demonstrating that switching
#'   wins approximately 2/3 of the time.
#'
#' @param n The number of games to simulate (default is 100).
#' 
#' @return The function returns a data frame with all game results and prints
#'   a table showing the win proportions for each strategy.
#'
#' @examples
#'   play_n_games(n = 100)
#'
#' @export
play_n_games <- function( n=100 )
{
  
  library( dplyr )
  results.list <- list()   # collector
  loop.count <- 1
  
  for( i in 1:n )  # iterator
  {
    game.outcome <- play_game()
    results.list[[ loop.count ]] <- game.outcome 
    loop.count <- loop.count + 1
  }
  
  results.df <- dplyr::bind_rows( results.list )
  
  table( results.df ) %>% 
    prop.table( margin=1 ) %>%  # row proportions
    round( 2 ) %>% 
    print()
  
  return( results.df )
  
}
