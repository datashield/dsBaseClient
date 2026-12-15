#'
#' @title ds.round
#' @description Generates objects using a server-side object, which can be either a vector or 
#' a data-frame column. Supports five operations:  
#' 1. (\code{round})  
#' 2. (\code{ceiling})  
#' 3. (\code{floor})
#' 4. (\code{trunc})
#' 5. (\code{signif})
#' where each function in baseR is applied on the server side to the specified object.
#' 
#' @details 
#' Note: \code{add.column = TRUE} is only valid for data-frame inputs.
#' 
#' Server function called: \code{roundDS}
#' 
#' @param x Character vector specifying the server-side object(s). For data-frame columns, use the format \code{df$column}. 
#' @param type Character string specifying the operation: \code{"round"}, \code{"ceiling"}, \code{"floor"},
#' \code{trunc}, or \code{"signif"}.
#' @param digits Number of digits to be used in arguments \code{"round"} and \code{"signif"}.
#' @param add.column Logical. If \code{FALSE}, the result is created as a new server-side object; 
#' if \code{TRUE}, the result is added as a new column in the existing data-frame. Default is \code{FALSE}.
#' @param newobj Character string for the name of the object that will be created on the server. Default is \code{"rounding.result"}.
#' @param datasources A list of \code{\link[DSI]{DSConnection-class}} objects obtained after login. 
#' If the \code{datasources} argument is not specified the default set of connections will be used: 
#' see \code{\link[DSI]{datashield.connections_default}}.
#' 
#' 
#' @examples
#' \dontrun{
#'   ## Version 6, for version 5 see the Wiki
#'
#'   # connecting to the Armadillo/Opal servers
#'
#'   require('DSI')
#'   require('DSMolgenisArmadillo')
#'   require('DSOpal')
#'   require('dsBaseClient')
#'
#'   armadillo_url <- "http://192.168.56.100:8080/"
#'   token <- armadillo.get_credentials(armadillo_url)
#'   builder <- DSI::newDSLoginBuilder()
#'   builder$append(server = "study1",
#'                  url = armadillo_url,
#'                  token = token@access_token,
#'                  table = "datashield/cnsim/CNSIM1", driver = "ArmadilloDriver")
#'   builder$append(server = "study2",
#'                  url = "https://192.168.56.100:8443/",
#'                  user = "administrator", password = "datashield_test&",
#'                  table = "CNSIM.CNSIM2", driver = "OpalDriver",
#'                  options = "list(ssl_verifyhost=0, ssl_verifypeer=0)")
#'   logindata <- builder$build()
#'
#'   connections <- DSI::datashield.login(logins = logindata, assign = TRUE, symbol = "D")
#'
#'   ds.make(toAssign = "D$LAB_TSC", newobj = 'LAB.TSC.obj', datasources = connections)
#'
#'   # Example 1: Give a numeric object, save as a new object
#'   ds.round("LAB.TSC.obj", digits=2, add.column = FALSE)
#'
#'   # Example 2: Give a column, save as a new column.
#'   ds.round("D$LAB_HDL", type = "ceiling", newobj = "LAB_rounded_HDL", add.column = TRUE)
#'
#'   # Clear the Datashield R sessions and logout
#'   datashield.logout(connections)
#' }
#'  
#' @author Zulal Bekerecioglu
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#'  Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @export
#'
#'
#'
ds.round <- function(x=NULL, type=c("round", "ceiling", "floor", "trunc", "signif"), digits=0, 
                     add.column = FALSE, newobj = "rounding.result", datasources = NULL) {

  datasources <- .resolveDatasources(datasources)

  .checkArgProvided(x, "an object name or column name")
  
  type <- match.arg(type)
  
  
  calltext <- call("roundDS", x, type, digits, add.column, newobj)
  
  if(!add.column){
    # Save the rounding result as a new object
    DSI::datashield.assign(datasources, symbol = newobj, calltext)
    
  } else {
    # If add.column is TRUE, first check whether the object is a column in a dataframe, 
    # if it is, save the result as a new column in that dataframe
    
    # Check if x contains a $
    if(!grepl("\\$", x)){
      stop("The argument `x` is not a column. To save the result, either provide a column (e.g., df$colname) or set add.column = FALSE.", call. = FALSE)
    } else {
      # Extract dataframe name 
      dataframe_name <- strsplit(x, "\\$")[[1]][1]
      
      # Assign as a column in the dataframe
      DSI::datashield.assign(datasources, symbol = dataframe_name, calltext)
      
    }
  }
  
}
#ds.round
