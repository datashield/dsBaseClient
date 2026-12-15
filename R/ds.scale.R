#'
#' @title Standardizes a server-side vector
#' @description Scales / standardizes a server-side vector using the scale function
#' 
#' @details 
#' Note: \code{add.column = TRUE} is only valid for data-frame inputs.
#' 
#' Server function called: \code{scaleDS}
#' 
#' @param x A character string specifying the server-side vector For data-frame columns, use the format \code{df$column}. 
#' @param newobj A character string for the name of the object that will be created on the server. Default is \code{"scaled.data"}.
#' @param add.column Logical. If \code{FALSE}, the result is created as a new server-side object; 
#' if \code{TRUE}, the result is added as a new column in the existing data-frame. Default is \code{FALSE}.
#' @param datasources A list of \code{\link[DSI]{DSConnection-class}} objects obtained after login. 
#' If the \code{datasources} argument is not specified the default set of connections will be used: 
#' see \code{\link[DSI]{datashield.connections_default}}.
#' 
#' 
#' 
#' @examples 
#' 
#' \dontrun{
#' 
#'   require('DSI')
#'   require('DSOpal')
#'   require('dsBaseClient')
#' 
#'   builder <- DSI::newDSLoginBuilder()
#'   builder$append(server = "study1",
#'                  url = "https://opal-demo.obiba.org",
#'                  user = "dsuser", password = "P@ssw0rd",
#'                  table = "GWAS.ega_phenotypes_1", driver = "OpalDriver")
#'   builder$append(server = "study2",
#'                  url = "https://opal-demo.obiba.org",
#'                  user = "dsuser", password = "P@ssw0rd",
#'                  table = "GWAS.ega_phenotypes_2", driver = "OpalDriver")
#'   logindata <- builder$build()
#' 
#'   # Log onto the remote Opal training servers
#'   connections <- DSI::datashield.login(logins = logindata, assign = TRUE, symbol = "D")
#' 
#'   ds.make(toAssign = "D$energy", newobj = 'energy.obj', datasources = connections)
#' 
#'   # Example 1: Give a column, save as a new column
#'   ds.scale(x="D$age_recruitment", newobj="scaled.age.recruitment", add.column=TRUE)
#' 
#'   # Example 2: Give a numeric object, save as a new object
#'   ds.scale(x="energy.obj", newobj="scaled.energy", add.column=FALSE)
#'   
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

ds.scale <- function(x=NULL, newobj="scaled.data", add.column=FALSE, datasources = NULL) {
  
  datasources <- .resolveDatasources(datasources)

  .checkArgProvided(x, "an object name or column name")
  
  calltext <- call("scaleDS", x, newobj, add.column)
  
  is_dataframe <- grepl("\\$", x)
  
  if(is_dataframe) {
    # Extract data-frame and column name 
    dataframe_name <- strsplit(x, "\\$")[[1]][1]
    column_name <- strsplit(x, "\\$")[[1]][2]
  }
  
  # Data-frame object
  # Save as a new object
  if(!add.column&&is_dataframe){
    DSI::datashield.assign(datasources, symbol = newobj, calltext)
    
    
  } else if(add.column&&is_dataframe) { # Save as a new column
    DSI::datashield.assign(datasources, symbol = dataframe_name, calltext)
  
    
  } else if(!add.column&&!is_dataframe) { # Vector object, only saving as a new object is valid
    DSI::datashield.assign(datasources, symbol = newobj, calltext)
    
    
  } else {
    stop("The argument 'x' is not a column. To save the result, 
         either provide a column (e.g., df$colname) or set add.column = FALSE.", call. = FALSE)
    
  }
  
  
}
#ds.scale