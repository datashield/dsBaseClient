#'
#' @title Creates date objects using a server-side object
#' @description Generates objects using a server-side object, which can be either a vector or 
#' a data-frame column. Supports three operations:  
#' 1. Extract components of a date (\code{extractdate})  
#' 2. Combine numeric year, month, and day into a full date (\code{makedate})  
#' 3. Compute the time interval between two dates (\code{timebetween})
#' 
#' @details 
#' If the input is a data-frame column, it must be provided in the \code{x} argument as data-frame$column. 
#' Inputs for \code{extractdate} and \code{timebetween} must be date objects.  
#' For \code{makedate}, three numeric vectors (year, month, day) must be provided in the correct order.  
#' The \code{add.column} argument determines whether the result is added as a new column in the existing 
#' data-frame (\code{TRUE}), or created as a new server-side object (\code{FALSE}).
#' For \code{timebetween}, \code{months(1)} and \code{years(1)} are calendar periods (from the \code{lubridate} package). 
#' The expression \code{interval() \%/\% months(1)} counts whole calendar months between two dates.  
#' Examples: Jan 31 → Feb 2 = 0 months; Jan 31 → Mar 2 = 1 month.  
#' \code{days(1)}, it counts fixed 24-hour durations.  
#' Note: \code{add.column = TRUE} is only valid for data-frame inputs.
#' 
#' Server function called: \code{dateDS}
#' 
#' @param x Character vector specifying the server-side object(s). For data-frame columns, use the format \code{df$column}. 
#' @param type Character string specifying the operation: \code{"extractdate"}, \code{"makedate"}, or \code{"timebetween"}.
#' @param newobj Character string for the name of the object that will be created on the server. Default is \code{"date.result"}.
#' @param unit Character string specifying the unit for \code{extractdate} or \code{timebetween}: \code{"days"}, \code{"months"}, or \code{"years"}.
#' @param add.column Logical. If \code{FALSE}, the result is created as a new server-side object; 
#' if \code{TRUE}, the result is added as a new column in the existing data-frame. Default is \code{FALSE}.
#' @param datasources A list of \code{\link[DSI]{DSConnection-class}} objects obtained after login. 
#' If the \code{datasources} argument is not specified the default set of connections will be used: 
#' see \code{\link[DSI]{datashield.connections_default}}.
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
#'                url = "https://opal-demo.obiba.org",
#'                user = "dsuser", password = "P@ssw0rd",
#'                table = "GWAS.ega_phenotypes_1", driver = "OpalDriver")
#'   builder$append(server = "study2",
#'                url = "https://opal-demo.obiba.org",
#'                user = "dsuser", password = "P@ssw0rd",
#'                table = "GWAS.ega_phenotypes_2", driver = "OpalDriver")
#' 
#'   logindata <- builder$build()
#'   connections <- DSI::datashield.login(logins = logindata, assign = TRUE, symbol = "D")
#'
#'   ds.make(toAssign = "D$date_diagnosis",
#'           newobj = 'diagnosis_date', datasources = connections)
#'   ds.date(x="D$date_diagnosis", type = "extractdate",
#'         newobj = "diag_month", unit = "months", add.column = TRUE)
#'   ds.date(x="D$date_diagnosis", type = "extractdate",
#'           newobj = "diag_day", unit = "days", add.column = TRUE)
#' 
#' 
#'   # Example 1: Create a new object by extracting the year from an object
#'   ds.date(x="diagnosis_date", type = "extractdate",
#'           newobj = "diagnosis_year", unit = "years", add.column = FALSE)
#' 
#'   # Example 2: Create a new column by extracting year from an object. This will result in an error since
#'   # creating a new column option requires a dataframe input.
#'   ds.date(x="diagnosis_date", type = "extractdate",
#'           newobj = "diagnosis_year", unit = "years", add.column = TRUE)
#' 
#'   # Example 3: Create a new date column by combining 3 objects: 2 columns and 1 vector.
#'   ds.date(x=c("diagnosis_year", "D$diag_month", "D$diag_day"), type = "makedate",
#'           newobj = "combined_date", add.column = TRUE)
#' 
#'   # Example 4: Create a new object by calculating time between one column and one object in months.
#'   ds.date(x=c("diagnosis_date", "D$date_death"), type = "timebetween",
#'           newobj = "timebetween.months", unit = "months", add.column = FALSE)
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



ds.date <- function(x=NULL, type=c("extractdate", "makedate", "timebetween"),
                    unit=c("days", "months", "years"), add.column=FALSE, 
                    newobj="date.result", datasources = NULL) {
  
  datasources <- .resolveDatasources(datasources)
  
  unit <- match.arg(unit)

  type <- match.arg(type)
  
  .checkArgProvided(x, "an object name or column name")
  
  # If add.column is TRUE, then inputs must have at least one column, i.e. one element should have $. 
  # If there are multiple columns, then the df must be shared.
  if (add.column) {
    error_message <- "Input object not valid: when 'add.column' is TRUE, at least one element must be a column.
    If multiple columns are specified, they must all belong to the same dataframe."
    
    # Identify elements that contain a $
    has_dollar <- grepl("\\$", x, perl = TRUE)
    
    # At least one element must contain $
    if (!any(has_dollar)) stop(error_message, call. = FALSE)
    
    # Multiple $ elements: check that the prefix before $ is identical
    if (sum(has_dollar) > 1) {
      prefixes <- vapply(strsplit(x[has_dollar], "\\$", perl = TRUE),
                         function(x) x[[1]], FUN.VALUE = character(1))
      if (length(unique(prefixes)) != 1) stop(error_message, call. = FALSE)
      
      common_df <- unique(prefixes)
    } else {
      # Single $ element: ensure both prefix and suffix are non-empty
      parts <- strsplit(x[has_dollar], "\\$", perl = TRUE)[[1]]
      if (length(parts) != 2 || !nzchar(parts[1]) || !nzchar(parts[2])) stop(error_message, call. = FALSE)
      
      common_df <- parts[1]
    }
  }
  
  
  if (type == "makedate" && !(is.character(x) && length(x) == 3)) {
    stop("For 'makedate', x must be a character vector of length 3 (year, month, day).")
  }

  if (type == "timebetween" && !(is.character(x) && length(x) == 2)) {
    stop("For 'timebetween', x must be a character vector of length 2 (start column, end column).")
  }

  calltext <- call("dateDS", x, type, newobj, unit, add.column)
  symbol <- if (add.column) common_df else newobj
  DSI::datashield.assign(datasources, symbol = symbol, calltext)

}
#ds.date