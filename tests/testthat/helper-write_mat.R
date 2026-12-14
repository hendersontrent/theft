# Minimal MAT-file (version 5) writer for testing process_hctsa_file, as R.matlab::writeMat can't write cell arrays.
# Supports numeric matrices and vectors, strings, and cell arrays of those.

mat_int32 <- function(x){writeBin(as.integer(x), raw(), size = 4, endian = "little")}

mat_element <- function(type, data){
  c(mat_int32(c(type, length(data))), data, as.raw(rep(0, (8 - length(data) %% 8) %% 8)))
}

mat_array <- function(class, dims, name, body){
  content <- c(mat_element(6, mat_int32(c(class, 0))), mat_element(5, mat_int32(dims)),
               mat_element(1, charToRaw(name)), body)
  c(mat_int32(c(14, length(content))), content)
}

# Vectors are written as column vectors unless row = TRUE; matrices keep their shape

mat_numeric <- function(x, name = "", row = FALSE){
  dims <- if(is.matrix(x)) dim(x) else if(row) c(1, length(x)) else c(length(x), 1)
  mat_array(6, dims, name, mat_element(9, writeBin(as.double(x), raw(), size = 8, endian = "little")))
}

mat_string <- function(x, name = ""){
  mat_array(4, c(1, nchar(x)), name, mat_element(4, writeBin(utf8ToInt(x), raw(), size = 2, endian = "little")))
}

mat_cell <- function(elements, name){
  mat_array(1, c(length(elements), 1), name, do.call(c, elements))
}

write_mat <- function(file, ...){
  header <- charToRaw(formatC("MATLAB 5.0 MAT-file, written by theft tests", width = -116))
  header <- c(header, as.raw(rep(0, 8)), writeBin(c(256L, 0x4D49L), raw(), size = 2, endian = "little"))
  writeBin(c(header, ...), file)
}

# An hctsa Input File Format 1 file; timeSeriesData is a list of vectors (written as a cell array) or a matrix

write_hctsa_mat <- function(file, timeSeriesData, labels, keywords, row = FALSE){
  if(is.list(timeSeriesData)){
    ts_element <- mat_cell(lapply(timeSeriesData, mat_numeric, row = row), "timeSeriesData")
  } else{
    ts_element <- mat_numeric(timeSeriesData, "timeSeriesData")
  }

  write_mat(file, ts_element,
            mat_cell(lapply(labels, mat_string), "labels"),
            mat_cell(lapply(keywords, mat_string), "keywords"))
}
