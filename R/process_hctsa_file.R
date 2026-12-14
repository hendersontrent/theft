#---------------- Helper function ------------------

# readMat returns each cell of a cell array as a list holding the cell's contents (a 1 x 1 character matrix for a string)

hctsa_strings <- function(x){
  vapply(x, function(cell){paste(as.character(unlist(cell)), collapse = "")}, character(1), USE.NAMES = FALSE)
}

#---------------- Core function ------------------

#' Load in hctsa formatted MATLAB files of time series data into a tidy format ready for feature extraction
#'
#' @importFrom rlang .data
#' @importFrom R.matlab readMat
#' @importFrom purrr map_df
#' @import dplyr
#' @param data \code{string} specifying the filepath to the \code{MATLAB} file to parse. The file should hold the three variables of \code{hctsa}'s Input File Format 1: \code{timeSeriesData} (a cell array with one vector of values per time series, or a matrix with one time series per row), \code{labels} (a cell array of unique time-series labels), and \code{keywords} (a cell array of keywords for each time series)
#' @return an object of class \code{tbl_ts} with key variables \code{id} (from \code{labels}) and \code{group} (from \code{keywords}), index \code{timepoint}, and measured variable \code{values}, ready for \code{calculate_features}
#' @author Trent Henderson
#' @export
#'

process_hctsa_file <- function(data){

  if(!is.character(data)){
    stop("data should be a string specifying the filepath to the MATLAB file to parse")
  }

  # Read MATLAB file into list

  d <- R.matlab::readMat(data)
  theNames <- names(d)
  correctNames <- c("timeSeriesData", "labels", "keywords")

  if(length(theNames) != 3){
    stop("3 variables should be 'timeSeriesData', 'labels', and 'keywords'.")
  }

  if(setequal(theNames, correctNames) == FALSE){
    stop("3 variables should be 'timeSeriesData', 'labels', and 'keywords'.")
  }

  # One vector of values per time series, whether stored as a cell array (each a row or column vector) or a matrix (one per row)

  if(is.list(d$timeSeriesData)){
    timeSeriesData <- lapply(d$timeSeriesData, unlist)
  } else{
    tsMatrix <- as.matrix(d$timeSeriesData)
    timeSeriesData <- lapply(seq_len(nrow(tsMatrix)), function(i){tsMatrix[i, ]})
  }

  labels <- hctsa_strings(d$labels)
  keywords <- hctsa_strings(d$keywords)

  if(length(labels) != length(timeSeriesData) || length(keywords) != length(timeSeriesData)){
    stop("'timeSeriesData', 'labels', and 'keywords' should have one entry per time series.")
  }

  if(anyDuplicated(labels)){
    stop("Each time series should have a unique entry in 'labels'.")
  }

  if(!all(vapply(timeSeriesData, is.numeric, logical(1)))){
    stop("Non-numerics identified in values.")
  }

  # Parse into single tidy tsibble

  myData <- seq_along(timeSeriesData) %>%
    purrr::map_df(~ data.frame(id = labels[.x], group = keywords[.x],
                               timepoint = seq_along(timeSeriesData[[.x]]),
                               values = as.numeric(timeSeriesData[[.x]])))

  myData <- tsibble::as_tsibble(myData, key = c("id", "group"), index = "timepoint")
  return(myData)
}
