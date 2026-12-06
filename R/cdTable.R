#' Utility function. Put a boolean table in complete disjunctive form.
#' 
#' @param bt A boolean table. The last column is TRUE/FALSE values The function will retain TRUE values for the result.
#' @param variables A list of variables with their values.
#' @param row_Names Add roownames or not. Valuues = c(TRUE, FALSE). Default = FALSE.
#' @return The boolean table converted in complete disjunctive form. A row of ones is added at the bottom of the table for the frame.
#' @author Claude Boivin
#'  
#' @examples 
#' table<- matrix(c(1,1,0,0,1,1,1:3,1,2,1,1,0,1,0,1,1),ncol =3) 
#' vars <- list(
#' X1 = c(1, 0),
#' Z = c("1", "2", "3")
#' )
#' cdTable(bt=table, variables=vars)
#' 
#' @export
#' 
cdTable <- function(bt, variables, row_Names = FALSE ) {
#
# TOADD: INPUT CHECKS
# put the table in complete disjunctive form
# keep TRUE rows only
z1=bt[bt[,ncol(bt)] == TRUE,]
z2=z1[,1:(ncol(z1)-1)]
#
# create matrix of result
#  First variable
rlist1 <- as.list(z2[,1])
rlist1[[1+shape(rlist1)]] <- variables[[1]]
cd_bt <- ttmatrix(rlist1)
#
# Loop
# cdtable <- matrix(nrow=1+nrow(z2), ncol=shape(variables))
for (i in 2:shape(variables)) {
  rlist1 <- as.list(z2[,i])
  rlist1[[1+shape(rlist1)]] <- variables[[i]]
  zrlist1=ttmatrix(rlist1)
  cd_bt <-cbind(cd_bt, zrlist1)
}
if (row_Names == TRUE) {
rownames(cd_bt) <- nameRows(cd_bt)
}
return(cd_bt)
}
