#' Multiple DSC
#' Utility function.
#' @param dsm_names The names of the relations, which are objects of class "DSMspec".
#' @param verbose = TRUE: print steps on the console. Default = FALSE.
#' @return A DSM class object.
#' @author Claude Boivin
#' @export
#' 
mDSC <- function(dsm_names, verbose = FALSE) {
  #
  # 1. Inputs checks
  # --string of names of DSMspec
  # - Is DSMspec?
  # number of DSMspecs
  
  # 2. Computation
  nb_dsm <- length(dsm_names)
  dsm_nb <- 1:nb_dsm
  comb_dsm <- DSC(get(dsm_names[dsm_nb[1]]), get(dsm_names[dsm_nb[2]]))
  # loop if more than one relation
  if (nb_dsm > 2) {
    for(j in 3:nb_dsm) {
      # A: combine two relations
      if ( verbose == TRUE )  {
        cat("print commbination:", j-2,j-1, "\n")
        printDSM(comb_dsm)
      }
      comb_dsm <- DSC(comb_dsm, get(dsm_names[dsm_nb[j]]))
    }
    if ( verbose == TRUE )  {
      cat("print Final commbination:", "\n")
      printDSM(comb_dsm)
    }
  } 
  return(comb_dsm)
}