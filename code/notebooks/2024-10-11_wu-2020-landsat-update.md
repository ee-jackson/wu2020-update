# Wu et al. 2020 Landsat data update
Andy Hector, Jinhui Wu, Toby Jackson

This document provides an update to Wu et al. 2020 by examining the
updated version of the Landsat data (Written by Hector, Wu and/based on
Toby Jackson).

## Packages

Create plots_sbe dataframe with the design variables (no response
variables yet) and SBE plot polygons:

``` r
plots_sbe <- 
  terra::vect(here::here("data","SBE Planned.gpkg")) %>%
  terra::project("epsg:32650") %>% 
  sf::st_as_sf()
# add plot ID numbers 1-124
plots_sbe$ID <- seq(1, nrow(plots_sbe))
```

Structure of plots_sbe dataframe:

``` r
str(plots_sbe)
```

    Classes 'sf' and 'data.frame':  124 obs. of  13 variables:
     $ plot      : int  55 124 60 51 35 6 5 105 100 95 ...
     $ block     : chr  "South" "North" "South" "South" ...
     $ species_ri: int  16 16 4 16 4 4 16 4 16 0 ...
     $ species_co: chr  "16_spp" "16_spp" "4_15" "16_spp" ...
     $ climber_cu: chr  "No" "No" "No" "No" ...
     $ generic_di: int  5 5 4 5 4 2 5 4 5 0 ...
     $ canopy_typ: chr  "Thick" "Thick" "Thick" "Thick" ...
     $ canopy_str: chr  "SMT" "SMT" "SMT" "SMT" ...
     $ planted   : chr  "Planted" "Planted" "Planted" "Planted" ...
     $ treatment : chr  "16_spp" "16_spp" "4_spp" "16_spp" ...
     $ random    : chr  "Yes" "No" "Yes" "Yes" ...
     $ geometry  :sfc_POLYGON of length 124; first list element: List of 1
      ..$ : num [1:8, 1:2] 573735 573538 573530 573530 573539 ...
      ..- attr(*, "class")= chr [1:3] "XY" "POLYGON" "sfg"
     $ ID        : int  1 2 3 4 5 6 7 8 9 10 ...
     - attr(*, "sf_column")= chr "geometry"
     - attr(*, "agr")= Factor w/ 3 levels "constant","aggregate",..: NA NA NA NA NA NA NA NA NA NA ...
      ..- attr(*, "names")= chr [1:12] "plot" "block" "species_ri" "species_co" ...

``` r
#head(plots_sbe)
```

Load the landsat data as a stacked raster (TJ):

``` r
landsat <- terra::rast(list.files(here::here("data"), 
                                  pattern = ".tif", full.names = T))
# str(landsat) # S4 class 'SpatRaster' [package "terra"]
```

Define function to clip landsat data to plot polygons (TJ):

``` r
clip_landsat_long <- function(landsat, plot_polygons, site) {
  this_landsat = terra::extract(landsat, plot_polygons)
  landsat_dt <- left_join(plot_polygons %>% st_drop_geometry(),this_landsat, by = "ID")
  landsat_dt_long <- landsat_dt %>% 
  pivot_longer(cols = c("2000","2005","2010","2015","2020"), names_to = "year",values_to = "landsat_class")
  landsat_dt_long$site = site
  return(landsat_dt_long)
}
```

Run landsat clipping function for SBE:

``` r
landsat_sbe <- clip_landsat_long(landsat, plot_polygons = plots_sbe, site = "SBE")
```

    Warning: [extract] transforming vector data to the CRS of the raster

Structure of landsat_sbe (length = 31,705):

``` r
str(landsat_sbe)
```

    tibble [31,705 × 15] (S3: tbl_df/tbl/data.frame)
     $ plot         : int [1:31705] 55 55 55 55 55 55 55 55 55 55 ...
     $ block        : chr [1:31705] "South" "South" "South" "South" ...
     $ species_ri   : int [1:31705] 16 16 16 16 16 16 16 16 16 16 ...
     $ species_co   : chr [1:31705] "16_spp" "16_spp" "16_spp" "16_spp" ...
     $ climber_cu   : chr [1:31705] "No" "No" "No" "No" ...
     $ generic_di   : int [1:31705] 5 5 5 5 5 5 5 5 5 5 ...
     $ canopy_typ   : chr [1:31705] "Thick" "Thick" "Thick" "Thick" ...
     $ canopy_str   : chr [1:31705] "SMT" "SMT" "SMT" "SMT" ...
     $ planted      : chr [1:31705] "Planted" "Planted" "Planted" "Planted" ...
     $ treatment    : chr [1:31705] "16_spp" "16_spp" "16_spp" "16_spp" ...
     $ random       : chr [1:31705] "Yes" "Yes" "Yes" "Yes" ...
     $ ID           : num [1:31705] 1 1 1 1 1 1 1 1 1 1 ...
     $ year         : chr [1:31705] "2000" "2005" "2010" "2015" ...
     $ landsat_class: int [1:31705] 48 48 48 48 48 48 48 48 48 48 ...
     $ site         : chr [1:31705] "SBE" "SBE" "SBE" "SBE" ...

Summary of landsat_sbe

``` r
summary(landsat_sbe)
```

          plot           block             species_ri      species_co       
     Min.   :  1.00   Length:31705       Min.   : 0.000   Length:31705      
     1st Qu.: 32.00   Class :character   1st Qu.: 1.000   Class :character  
     Median : 61.00   Mode  :character   Median : 4.000   Mode  :character  
     Mean   : 62.28                      Mean   : 7.428                     
     3rd Qu.: 93.00                      3rd Qu.:16.000                     
     Max.   :124.00                      Max.   :16.000                     
      climber_cu          generic_di     canopy_typ         canopy_str       
     Length:31705       Min.   :0.000   Length:31705       Length:31705      
     Class :character   1st Qu.:1.000   Class :character   Class :character  
     Mode  :character   Median :4.000   Mode  :character   Mode  :character  
                        Mean   :2.961                                        
                        3rd Qu.:5.000                                        
                        Max.   :5.000                                        
       planted           treatment            random                ID        
     Length:31705       Length:31705       Length:31705       Min.   :  1.00  
     Class :character   Class :character   Class :character   1st Qu.: 32.00  
     Mode  :character   Mode  :character   Mode  :character   Median : 63.00  
                                                              Mean   : 62.65  
                                                              3rd Qu.: 94.00  
                                                              Max.   :124.00  
         year           landsat_class        site          
     Length:31705       Min.   : 36.00   Length:31705      
     Class :character   1st Qu.: 48.00   Class :character  
     Mode  :character   Median : 48.00   Mode  :character  
                        Mean   : 48.08                     
                        3rd Qu.: 48.00                     
                        Max.   :250.00                     

Summarize landsat data by year and treatment for graphing:

``` r
landsat_sbe_summary <- landsat_sbe %>% 
  group_by(year, treatment) %>% 
  filter(landsat_class < 49) %>% # These are the trees (see legend)
  summarize(num_pixels = n(),
            pixels_not_48 = sum(landsat_class != 48),
            pct_not_48 = 100*pixels_not_48/num_pixels,
            canopy_cover = 100 - pct_not_48)
```

    `summarise()` has grouped output by 'year'. You can override using the
    `.groups` argument.

``` r
print(landsat_sbe_summary, n = 25)
```

    # A tibble: 25 × 6
    # Groups:   year [5]
       year  treatment num_pixels pixels_not_48 pct_not_48 canopy_cover
       <chr> <chr>          <int>         <int>      <dbl>        <dbl>
     1 2000  0_spp            620            47       7.58         92.4
     2 2000  16_cut           804            73       9.08         90.9
     3 2000  16_spp          1613            91       5.64         94.4
     4 2000  1_spp           1608            92       5.72         94.3
     5 2000  4_spp           1688           106       6.28         93.7
     6 2005  0_spp            620            69      11.1          88.9
     7 2005  16_cut           804            92      11.4          88.6
     8 2005  16_spp          1613           122       7.56         92.4
     9 2005  1_spp           1608           132       8.21         91.8
    10 2005  4_spp           1688           119       7.05         93.0
    11 2010  0_spp            620            65      10.5          89.5
    12 2010  16_cut           804            82      10.2          89.8
    13 2010  16_spp          1613           103       6.39         93.6
    14 2010  1_spp           1608           106       6.59         93.4
    15 2010  4_spp           1688           119       7.05         93.0
    16 2015  0_spp            620            52       8.39         91.6
    17 2015  16_cut           804            67       8.33         91.7
    18 2015  16_spp          1613            84       5.21         94.8
    19 2015  1_spp           1608            87       5.41         94.6
    20 2015  4_spp           1688            98       5.81         94.2
    21 2020  0_spp            620            49       7.90         92.1
    22 2020  16_cut           804            72       8.96         91.0
    23 2020  16_spp          1613            67       4.15         95.8
    24 2020  1_spp           1608            70       4.35         95.6
    25 2020  4_spp           1688            84       4.98         95.0

structure landsat_sbe_summary (5 years x 5 treatment groups = 25):

``` r
str(landsat_sbe_summary)
```

    gropd_df [25 × 6] (S3: grouped_df/tbl_df/tbl/data.frame)
     $ year         : chr [1:25] "2000" "2000" "2000" "2000" ...
     $ treatment    : chr [1:25] "0_spp" "16_cut" "16_spp" "1_spp" ...
     $ num_pixels   : int [1:25] 620 804 1613 1608 1688 620 804 1613 1608 1688 ...
     $ pixels_not_48: int [1:25] 47 73 91 92 106 69 92 122 132 119 ...
     $ pct_not_48   : num [1:25] 7.58 9.08 5.64 5.72 6.28 ...
     $ canopy_cover : num [1:25] 92.4 90.9 94.4 94.3 93.7 ...
     - attr(*, "groups")= tibble [5 × 2] (S3: tbl_df/tbl/data.frame)
      ..$ year : chr [1:5] "2000" "2005" "2010" "2015" ...
      ..$ .rows: list<int> [1:5] 
      .. ..$ : int [1:5] 1 2 3 4 5
      .. ..$ : int [1:5] 6 7 8 9 10
      .. ..$ : int [1:5] 11 12 13 14 15
      .. ..$ : int [1:5] 16 17 18 19 20
      .. ..$ : int [1:5] 21 22 23 24 25
      .. ..@ ptype: int(0) 
      ..- attr(*, ".drop")= logi TRUE

Summary:

``` r
summary(landsat_sbe_summary)
```

         year            treatment           num_pixels   pixels_not_48   
     Length:25          Length:25          Min.   : 620   Min.   : 47.00  
     Class :character   Class :character   1st Qu.: 804   1st Qu.: 69.00  
     Mode  :character   Mode  :character   Median :1608   Median : 84.00  
                                           Mean   :1267   Mean   : 85.92  
                                           3rd Qu.:1613   3rd Qu.:103.00  
                                           Max.   :1688   Max.   :132.00  
       pct_not_48      canopy_cover  
     Min.   : 4.154   Min.   :88.56  
     1st Qu.: 5.721   1st Qu.:91.61  
     Median : 7.050   Median :92.95  
     Mean   : 7.356   Mean   :92.64  
     3rd Qu.: 8.387   3rd Qu.:94.28  
     Max.   :11.443   Max.   :95.85  

## Visualisation

Plot canopy cover results

``` r
ggplot(data = landsat_sbe_summary, aes(year, canopy_cover, color = treatment, group = treatment)) +
  geom_point() + 
  geom_line() +
  ylab("Landsat canopy above 25 m (%)") + 
  theme_bw()
```

<div id="fig-1">

<img src="figures/2024-10-11_wu-2020-landsat-update/fig-1-1.png"
id="fig-1" />


Figure 1

</div>

- No uncertainty here so don’t over-interpret differences in means - see
  plot below with individual data points.
- Bigger pre-planting differences than in Wu 2020 and Veryard 2023 -
  need to analyse changes?
- Canopy cover declines from 2000 to 2005 (line clearing?), then
  recovers (or increases further).
- Two groups: {Unplanted + climber cut plots} vs. {Enrichment planted
  plots (1 + 4 + 16 species)}?

------------------------------------------------------------------------

For analysis we need to summarize by plot:

``` r
landsat_sbe_plots <- landsat_sbe %>% 
  group_by(year, plot) %>% 
  filter(landsat_class < 49) %>% # These are the trees (see legend)
  summarize(num_pixels = n(),
            pixels_not_48 = sum(landsat_class != 48),
            pct_not_48 = 100*pixels_not_48/num_pixels,
            canopy_cover = 100 - pct_not_48)
```

    `summarise()` has grouped output by 'year'. You can override using the
    `.groups` argument.

``` r
head(landsat_sbe_plots)
```

    # A tibble: 6 × 6
    # Groups:   year [1]
      year   plot num_pixels pixels_not_48 pct_not_48 canopy_cover
      <chr> <int>      <int>         <int>      <dbl>        <dbl>
    1 2000      1         49             1       2.04         98.0
    2 2000      2         49             1       2.04         98.0
    3 2000      3         49             1       2.04         98.0
    4 2000      4         42             0       0           100  
    5 2000      5         42             1       2.38         97.6
    6 2000      6         48             0       0           100  

``` r
str(landsat_sbe_plots)
```

    gropd_df [620 × 6] (S3: grouped_df/tbl_df/tbl/data.frame)
     $ year         : chr [1:620] "2000" "2000" "2000" "2000" ...
     $ plot         : int [1:620] 1 2 3 4 5 6 7 8 9 10 ...
     $ num_pixels   : int [1:620] 49 49 49 42 42 48 50 56 56 58 ...
     $ pixels_not_48: int [1:620] 1 1 1 0 1 0 0 0 0 0 ...
     $ pct_not_48   : num [1:620] 2.04 2.04 2.04 0 2.38 ...
     $ canopy_cover : num [1:620] 98 98 98 100 97.6 ...
     - attr(*, "groups")= tibble [5 × 2] (S3: tbl_df/tbl/data.frame)
      ..$ year : chr [1:5] "2000" "2005" "2010" "2015" ...
      ..$ .rows: list<int> [1:5] 
      .. ..$ : int [1:124] 1 2 3 4 5 6 7 8 9 10 ...
      .. ..$ : int [1:124] 125 126 127 128 129 130 131 132 133 134 ...
      .. ..$ : int [1:124] 249 250 251 252 253 254 255 256 257 258 ...
      .. ..$ : int [1:124] 373 374 375 376 377 378 379 380 381 382 ...
      .. ..$ : int [1:124] 497 498 499 500 501 502 503 504 505 506 ...
      .. ..@ ptype: int(0) 
      ..- attr(*, ".drop")= logi TRUE

Missing columns for: site, block, species_ri, species_co, climber_cu,
generic_di, canopy_typ, canopy_str, planted, treatment, random, ID,
year, landsat_class. These are in plots_sbe - therefore join
landsat_sbe_plots with plots_sbe:

``` r
landsat_new <-
  plots_sbe |>
  left_join(landsat_sbe_plots)
```

    Joining with `by = join_by(plot)`

``` r
str(landsat_new)
```

    Classes 'sf' and 'data.frame':  620 obs. of  18 variables:
     $ plot         : int  55 55 55 55 55 124 124 124 124 124 ...
     $ block        : chr  "South" "South" "South" "South" ...
     $ species_ri   : int  16 16 16 16 16 16 16 16 16 16 ...
     $ species_co   : chr  "16_spp" "16_spp" "16_spp" "16_spp" ...
     $ climber_cu   : chr  "No" "No" "No" "No" ...
     $ generic_di   : int  5 5 5 5 5 5 5 5 5 5 ...
     $ canopy_typ   : chr  "Thick" "Thick" "Thick" "Thick" ...
     $ canopy_str   : chr  "SMT" "SMT" "SMT" "SMT" ...
     $ planted      : chr  "Planted" "Planted" "Planted" "Planted" ...
     $ treatment    : chr  "16_spp" "16_spp" "16_spp" "16_spp" ...
     $ random       : chr  "Yes" "Yes" "Yes" "Yes" ...
     $ ID           : int  1 1 1 1 1 2 2 2 2 2 ...
     $ year         : chr  "2000" "2005" "2010" "2015" ...
     $ num_pixels   : int  49 49 49 49 49 49 49 49 49 49 ...
     $ pixels_not_48: int  0 0 0 0 0 7 7 10 8 6 ...
     $ pct_not_48   : num  0 0 0 0 0 ...
     $ canopy_cover : num  100 100 100 100 100 ...
     $ geometry     :sfc_POLYGON of length 620; first list element: List of 1
      ..$ : num [1:8, 1:2] 573735 573538 573530 573530 573539 ...
      ..- attr(*, "class")= chr [1:3] "XY" "POLYGON" "sfg"
     - attr(*, "sf_column")= chr "geometry"
     - attr(*, "agr")= Factor w/ 3 levels "constant","aggregate",..: NA NA NA NA NA NA NA NA NA NA ...
      ..- attr(*, "names")= chr [1:17] "plot" "block" "species_ri" "species_co" ...

Over time:

``` r
landsat_new |>
ggplot(aes(x = year, y = canopy_cover, colour = canopy_str, shape = canopy_str)) +
  geom_point() + 
  facet_grid(treatment ~ block) +
  ylab("Landsat canopy above 25 m (%)") + 
  theme_bw()
```

    Warning: The shape palette can deal with a maximum of 6 discrete values because more
    than 6 becomes difficult to discriminate
    ℹ you have requested 7 values. Consider specifying shapes manually if you need
      that many have them.

    Warning: Removed 100 rows containing missing values or values outside the scale range
    (`geom_point()`).

<div id="fig-2a">

<img src="figures/2024-10-11_wu-2020-landsat-update/fig-2a-1.png"
id="fig-2a" />


Figure 2

</div>

Low values for particular plots in some treatments? …block varies

Flipped

``` r
landsat_new |>
ggplot(aes(x = year, y = canopy_cover, colour = canopy_str, shape = canopy_str)) +
  geom_point() + 
  facet_grid(block ~ treatment) +
  ylab("Landsat canopy above 25 m (%)") + 
  coord_flip() + 
  theme_bw()
```

    Warning: The shape palette can deal with a maximum of 6 discrete values because more
    than 6 becomes difficult to discriminate
    ℹ you have requested 7 values. Consider specifying shapes manually if you need
      that many have them.

    Warning: Removed 100 rows containing missing values or values outside the scale range
    (`geom_point()`).

<div id="fig-2b">

<img src="figures/2024-10-11_wu-2020-landsat-update/fig-2b-1.png"
id="fig-2b" />


Figure 3

</div>

``` r
landsat_new |>
ggplot(aes(x = year, y = canopy_cover, colour = block)) +
  geom_point() + 
  facet_wrap(~species_co) +
  ylab("Landsat canopy above 25 m (%)") + 
  theme_bw()
```

<div id="fig-3">

<img src="figures/2024-10-11_wu-2020-landsat-update/fig-3-1.png"
id="fig-3" />


Figure 4

</div>

Strange patterns! Lower range of cover values for monocultures… …but
even prior to planting This is v odd as plots WERE assigned at random
within blocks (and one rep in each block) - I did it myself Climber
cutting effects only applied many years after start (2011 on ?) - no
evident here.

I am not sure I trust this data - it is much odder than the old version!

## Appendix: TJ

I assume that the new Landsat rasters are ‘better’ than the old ones as
they have been classified using an updated model with more training
data. However, they will still have the same fundamental limitation that
passive remote sensing struggles to distinguish moderately tall forests
from very tall forests. I guess this is why the new version has a single
class for all forests above 25 m.
