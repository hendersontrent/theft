# Load in hctsa formatted MATLAB files of time series data into a tidy format ready for feature extraction

Load in hctsa formatted MATLAB files of time series data into a tidy
format ready for feature extraction

## Usage

``` r
process_hctsa_file(data)
```

## Arguments

- data:

  `string` specifying the filepath to the `MATLAB` file to parse. The
  file should hold the three variables of `hctsa`'s Input File Format 1:
  `timeSeriesData` (a cell array with one vector of values per time
  series, or a matrix with one time series per row), `labels` (a cell
  array of unique time-series labels), and `keywords` (a cell array of
  keywords for each time series)

## Value

an object of class `tbl_ts` with key variables `id` (from `labels`) and
`group` (from `keywords`), index `timepoint`, and measured variable
`values`, ready for `calculate_features`

## Author

Trent Henderson
