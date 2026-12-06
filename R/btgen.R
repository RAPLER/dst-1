#' Utility function. Boolean table generator for variables with more than 2 possible values
#' #' @aliases generate_relation_table
#' 
#' @param vars A list of variables with their values.
#' @param relation_fn A function which works on the values of the variables and return a TRUE/FALSE result.
#' @param row_Names Add roownames or not. Valuues = c(TRUE, FALSE). Default = FALSE.
#' @return The boolean table converted in complete disjunctive form. A row of ones is added at the bottom of the table for the frame.
#' @author Claude Boivin, AI generated
#'  
#' @examples 
#' # Variables with more than 2 values
#' variables <- list(
#'   X = c(1, 2, 3),
#'   # Y = c("A", "B", "C"),
#'   Y = c(1, 2, 3),
#'   Z = c(TRUE, FALSE)
#' )
#' # Relation: X > 1 AND Y == "B" OR Z == TRUE
#' relation <- function(vals) {
#'   (vals$X > 1 && vals$Y == "B") || vals$Z 
#'   (vals$X > 1 && vals$Y == 2) || vals$Z 
#' }
#' # Generate table
#' zztable <- btgen(variables, relation)
#'  #Print result
#' print(zztable)
#' @export
#' 
# Function to generate the table
btgen <- function(vars, relation_fn) {
  # vars: named list where each element is a vector of possible values
  # relation_fn: function that takes a list of variable values and returns TRUE/FALSE
  
  # Validate inputs
  if (!is.list(vars) || length(vars) == 0) {
    stop("vars must be a non-empty named list of value vectors.")
  }
  if (!all(sapply(vars, function(v) length(v) > 0))) {
    stop("Each variable must have at least one possible value.")
  }
  if (!is.function(relation_fn)) {
    stop("relation_fn must be a function.")
  }
  
  # Generate all combinations
  grid <- expand.grid(vars, stringsAsFactors = FALSE)
  
  # Apply relation function to each row
  grid$Relation <- apply(grid, 1, function(row) {
    # Convert row to named list for relation_fn
    vals <- as.list(row)
    names(vals) <- names(vars)
    result <- relation_fn(vals)
    
    # Ensure result is logical
    if (!is.logical(result) || length(result) != 1) {
      stop("relation_fn must return a single TRUE/FALSE value.")
    }
    result
  })
  
  return(grid)
}


