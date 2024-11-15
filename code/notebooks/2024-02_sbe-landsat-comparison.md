# SBE Landsat Comparison
Toby Jackson
2024-11-15

This script analyzes the landsat classes for the Sabah Biodiversity
Experiment

Written by Toby Jackson (tobydjackson@gmail.com) in Feb 2024

``` r
library(magrittr); library(dplyr)
library(tidyr); library(ggplot2)
library(terra); library(sf)
```

Load the SBE plot polygons

``` r
plots_sbe=terra::vect(here::here("data","SBE Planned.gpkg")) %>% 
  terra::project("epsg:32650") %>% sf::st_as_sf()
plots_sbe$ID = seq(1,nrow(plots_sbe))
```

Load the landsat data as a stacked raster

``` r
landsat = terra::rast(list.files(here::here("data"),
                                 pattern=".tif",full.names=T))
```

Define function to clip landsat data to plot polygons

``` r
clip_landsat_long = function(landsat,plot_polygons,site) {
  this_landsat =  terra::extract(landsat,plot_polygons)
  landsat_dt = left_join(plot_polygons %>% 
                           st_drop_geometry(),this_landsat,by="ID")
  landsat_dt_long =landsat_dt %>% 
    pivot_longer(cols = c("2000","2005","2010","2015","2020"),
                 names_to = "year",values_to = "landsat_class")
  landsat_dt_long$site = site
  return(landsat_dt_long)
}
```

Run landsat clipping function for SBE

``` r
landsat_sbe = clip_landsat_long(landsat,plot_polygons = plots_sbe,site="SBE")
```

Summarize landsat data by year and treatment

``` r
landsat_sbe_summary = landsat_sbe %>% 
  group_by(year,treatment) %>% 
  filter(landsat_class<49) %>% # These are the trees (see legend)
  summarize(num_pixels = n(),
            pixels_not_48 = sum(landsat_class != 48),
            pct_not_48 = 100*pixels_not_48/num_pixels,
            canopy_cover = 100-pct_not_48)
```

Plot canopy cover results

``` r
ggplot(landsat_sbe_summary,aes(year,canopy_cover,color=treatment,group=treatment))+
  geom_point()+
  geom_line()+
  ylab("Landsat canopy above 25 m (%)")
```

![](figures/2024-02_sbe-landsat-comparison/unnamed-chunk-7-1.png)
