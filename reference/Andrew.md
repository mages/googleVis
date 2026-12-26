# Hurricane Andrew: googleVis example data set

Hurricane Andrew storm path from 16 August to 28 August 1992

## Usage

``` r
data(Andrew)
```

## Format

A data frame with 47 observations on the following 8 variables.

- `Date/Time UTC`:

  a POSIXct

- `Lat`:

  a numeric vector

- `Long`:

  a numeric vector

- `Pressure_mb`:

  a numeric vector

- `Speed_kt`:

  a numeric vector

- `Category`:

  a factor with levels `Hurricane` `Tropical Depression`
  `Tropical Storm`

- `LatLong`:

  a character vector

- `Tip`:

  a character vector

## Source

National Hurricane Center: <https://www.nhc.noaa.gov/1992andrew.html>

## Examples

``` r
data(Andrew)

AndrewGeoMap <- gvisGeoMap(Andrew, locationvar='LatLong', numvar='Speed_kt',
                          hovervar='Category',
                          options=list(width=800,height=400,
                          region='US', dataMode='Markers'))
#> Warning: GeoMap (gvisGeoMap) is Flash based, conisder using GeoChart (gvisGeoChart) instead.
#> For more details visit: goo.gl/tkiEV8

AndrewMap <- gvisMap(Andrew, 'LatLong' , 'Tip',
                           options=list(showTip=TRUE, showLine=TRUE,
                           enableScrollWheel=TRUE,
                           mapType='hybrid', useMapTypeControl=TRUE,
         width=800,height=400))

AndrewTable <- gvisTable(Andrew,options=list(width=800))

## Combine the outputs into one page:

AndrewVis <- gvisMerge(AndrewGeoMap, AndrewMap)

plot(AndrewVis)
#> starting httpd help server ...
#>  done
```
