library(googleVis)

data(Stock)
chart_date <- gvisAnnotationChart(
  Stock,
  datevar = "Date",
  numvar = "Value",
  idvar = "Device",
  titlevar = "Title",
  annotationvar = "Annotation",
  options = list(
    width = 600,
    height = 350,
    displayAnnotations = TRUE,
    legendPosition = "newRow",
    scaleColumns = "[0,1]",
    chart = "{chartArea:{backgroundColor:'#003b70'}}",
    zoomStartTime = as.Date("2008-01-04"),
    zoomEndTime = as.Date("2008-01-05")
  )
)

js_date <- chart_date$html$chart[["jsDrawChart"]]
stopifnot(
  grepl('options\\["zoomStartTime"\\] = new Date\\(2008,0,4\\);', js_date),
  grepl('options\\["zoomEndTime"\\] = new Date\\(2008,0,5\\);', js_date),
  !grepl('"2008-01-04"', js_date, fixed = TRUE),
  !grepl('"2008-01-05"', js_date, fixed = TRUE),
  grepl('options\\["width"\\] = 600;', js_date),
  grepl('options\\["height"\\] = 350;', js_date),
  grepl('options\\["displayAnnotations"\\] = true;', js_date),
  grepl('options\\["legendPosition"\\] = "newRow";', js_date),
  grepl('options\\["scaleColumns"\\] = \\[0,1\\];', js_date),
  grepl('options\\["chart"\\] = \\{chartArea:\\{backgroundColor:\'#003b70\'\\}\\};', js_date)
)

data(Andrew)
t_start <- as.POSIXct("1992-08-24 06:00:00", tz = "UTC")
t_end <- as.POSIXlt("1992-08-25 18:30:15", tz = "UTC")
chart_posix <- gvisAnnotationChart(
  Andrew,
  datevar = "Date/Time UTC",
  numvar = "Pressure_mb",
  options = list(
    zoomStartTime = t_start,
    zoomEndTime = t_end
  )
)

js_posix <- chart_posix$html$chart[["jsDrawChart"]]
stopifnot(
  grepl('options\\["zoomStartTime"\\] = new Date\\(1992,7,24,6,0,0\\);', js_posix),
  grepl('options\\["zoomEndTime"\\] = new Date\\(1992,7,25,18,30,15\\);', js_posix)
)

chart_na <- gvisAnnotationChart(
  Stock,
  datevar = "Date",
  numvar = "Value",
  idvar = "Device",
  options = list(zoomStartTime = as.Date(NA))
)
stopifnot(
  grepl('options\\["zoomStartTime"\\] = null;', chart_na$html$chart[["jsDrawChart"]])
)

chart_na_ct <- gvisAnnotationChart(
  Andrew,
  datevar = "Date/Time UTC",
  numvar = "Pressure_mb",
  options = list(zoomStartTime = as.POSIXct(NA))
)
stopifnot(
  grepl('options\\["zoomStartTime"\\] = null;', chart_na_ct$html$chart[["jsDrawChart"]])
)

chart_na_lt <- gvisAnnotationChart(
  Andrew,
  datevar = "Date/Time UTC",
  numvar = "Pressure_mb",
  options = list(zoomStartTime = as.POSIXlt(NA))
)
stopifnot(
  grepl('options\\["zoomStartTime"\\] = null;', chart_na_lt$html$chart[["jsDrawChart"]])
)

err_len0 <- tryCatch(
  gvisAnnotationChart(
    Stock,
    datevar = "Date",
    numvar = "Value",
    idvar = "Device",
    options = list(zoomStartTime = as.Date(character()))
  ),
  error = function(e) e
)
stopifnot(inherits(err_len0, "error"))

err_len2 <- tryCatch(
  gvisAnnotationChart(
    Stock,
    datevar = "Date",
    numvar = "Value",
    idvar = "Device",
    options = list(zoomStartTime = as.Date(c("2008-01-04", "2008-01-05")))
  ),
  error = function(e) e
)
stopifnot(inherits(err_len2, "error"))

err_len2_na <- tryCatch(
  gvisAnnotationChart(
    Stock,
    datevar = "Date",
    numvar = "Value",
    idvar = "Device",
    options = list(zoomStartTime = as.Date(c("2008-01-04", NA)))
  ),
  error = function(e) e
)
stopifnot(inherits(err_len2_na, "error"))

sub_date <- structure(as.Date("2008-01-04"), class = c("myDate", "Date"))
chart_sub <- gvisAnnotationChart(
  Stock,
  datevar = "Date",
  numvar = "Value",
  idvar = "Device",
  options = list(zoomStartTime = sub_date)
)
stopifnot(
  grepl('options\\["zoomStartTime"\\] = "2008-01-04";', chart_sub$html$chart[["jsDrawChart"]])
)
