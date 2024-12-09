# Look at new vs old data points
eleanorjackson
2024-12-09

Making some graphs of new vs old landsat data points - showing how new
is oddly variable.

``` r
library("tidyverse")
library("here")
library("patchwork")
library("terra")
library("sf")
```

## Get old data

``` r
landsat_old <-
  readRDS(here::here("data", 
                     "veryard2003",
                     "Landsat_SBE_Data.rds")) %>% 
  janitor::clean_names() %>% 
  mutate(epoch = case_when(
    year == "2000" ~ "1999 - 2001",
    year == "2005" ~ "2003 - 2008",
    year == "2010" ~ "2008 - 2012",
  )) %>% 
  mutate(treatment = fct_relevel(treatment, rev))
```

``` r
glimpse(landsat_old)
```

    Rows: 372
    Columns: 16
    $ block           <fct> South, South, South, South, South, South, South, South…
    $ plot            <fct> 1, 1, 1, 6, 6, 6, 9, 9, 9, 12, 12, 12, 16, 16, 16, 19,…
    $ spp_richness    <dbl> 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, …
    $ spp_comp        <fct> 4_13, 4_13, 4_13, 4_6, 4_6, 4_6, 4_3, 4_3, 4_3, 4_10, …
    $ climber_cutting <fct> No, No, No, No, No, No, No, No, No, No, No, No, No, No…
    $ year            <fct> 2000, 2005, 2010, 2000, 2005, 2010, 2000, 2005, 2010, …
    $ cover           <dbl> 72.12766, 73.93617, 77.17021, 73.47917, 77.41667, 78.0…
    $ gen_div         <fct> 4, 4, 4, 2, 2, 2, 2, 2, 2, 4, 4, 4, 4, 4, 4, 2, 2, 2, …
    $ canopy_type     <fct> Thick, Thick, Thick, Thick, Thick, Thick, Thin, Thin, …
    $ canopy_str      <fct> SMT, SMT, SMT, SMT, SMT, SMT, SM, SM, SM, T, T, T, T, …
    $ planting        <fct> Planted, Planted, Planted, Planted, Planted, Planted, …
    $ treatment       <fct> 4_spp, 4_spp, 4_spp, 4_spp, 4_spp, 4_spp, 4_spp, 4_spp…
    $ random          <fct> Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes,…
    $ pd              <dbl> 0.06551796, 0.06551796, 0.06551796, 0.04037708, 0.0403…
    $ fd              <dbl> 2.195097, 2.195097, 2.195097, 2.045044, 2.045044, 2.04…
    $ epoch           <chr> "1999 - 2001", "2003 - 2008", "2008 - 2012", "1999 - 2…

## Get new data

``` r
plots_sbe <- 
  terra::vect(here::here("data","SBE Planned.gpkg")) %>% 
  terra::project("epsg:32650") %>% 
  sf::st_as_sf() %>% 
  mutate(ID = plot)
```

``` r
landsat <- terra::rast(list.files(here::here("data"),
                                 pattern=".tif",full.names=T))
```

``` r
clip_landsat_long <- function(landsat,plot_polygons,site) {
  
  this_landsat <-  
    terra::extract(landsat,plot_polygons)
  landsat_dt <- 
    left_join(sf::st_drop_geometry(plot_polygons), 
              this_landsat, 
              by = "ID")
  landsat_dt_long <- 
    landsat_dt %>% 
    pivot_longer(cols = c("2000","2005","2010","2015","2020"),
                 names_to = "year", values_to = "landsat_class")
  
  return(landsat_dt_long)
}
```

``` r
landsat_sbe <- 
  clip_landsat_long(landsat = landsat,
                    plot_polygons = plots_sbe)

glimpse(landsat_sbe)
```

    Rows: 31,705
    Columns: 14
    $ plot          <int> 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, …
    $ block         <chr> "South", "South", "South", "South", "South", "South", "S…
    $ species_ri    <int> 16, 16, 16, 16, 16, 16, 16, 16, 16, 16, 16, 16, 16, 16, …
    $ species_co    <chr> "16_spp", "16_spp", "16_spp", "16_spp", "16_spp", "16_sp…
    $ climber_cu    <chr> "No", "No", "No", "No", "No", "No", "No", "No", "No", "N…
    $ generic_di    <int> 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5,…
    $ canopy_typ    <chr> "Thick", "Thick", "Thick", "Thick", "Thick", "Thick", "T…
    $ canopy_str    <chr> "SMT", "SMT", "SMT", "SMT", "SMT", "SMT", "SMT", "SMT", …
    $ planted       <chr> "Planted", "Planted", "Planted", "Planted", "Planted", "…
    $ treatment     <chr> "16_spp", "16_spp", "16_spp", "16_spp", "16_spp", "16_sp…
    $ random        <chr> "Yes", "Yes", "Yes", "Yes", "Yes", "Yes", "Yes", "Yes", …
    $ ID            <dbl> 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, 55, …
    $ year          <chr> "2000", "2005", "2010", "2015", "2020", "2000", "2005", …
    $ landsat_class <int> 48, 48, 48, 48, 48, 48, 48, 48, 48, 48, 47, 48, 48, 48, …

Landsat classes \< 49 include all trees

``` r
landsat_new <- 
  landsat_sbe %>% 
  group_by(year, treatment, plot) %>% 
  filter(landsat_class < 49) %>% # These are the trees (see legend)
  summarize(num_pixels = n(),
            pixels_not_48 = sum(landsat_class != 48),
            pct_not_48 = 100*pixels_not_48/num_pixels,
            canopy_cover = 100-pct_not_48) %>% 
  janitor::clean_names() %>% 
  filter(year %in% c("2000", "2005", "2010")) %>% 
  mutate(epoch = case_when(
    year == "2000" ~ "1999 - 2001",
    year == "2005" ~ "2003 - 2008",
    year == "2010" ~ "2008 - 2012"
  )) %>% 
  mutate(treatment = case_when(
    plot %in% c(3, 8, 15, 17, 21, 30, 31, 33, 38, 42, 45, 51, 53, 55, 62,
                63, 66, 72, 73, 75, 76, 83, 85, 87, 91, 92, 94, 96, 99, 100,
                103, 106, 111, 113, 115, 120, 123, 124) ~ "16_spp",
    .default = treatment
  )) %>% 
  mutate(treatment = as.factor(treatment),
         plot = as.factor(plot)) %>% 
  mutate(treatment = fct_relevel(treatment, rev)) 
```

## Combine old + new

``` r
glimpse(landsat_old)
```

    Rows: 372
    Columns: 16
    $ block           <fct> South, South, South, South, South, South, South, South…
    $ plot            <fct> 1, 1, 1, 6, 6, 6, 9, 9, 9, 12, 12, 12, 16, 16, 16, 19,…
    $ spp_richness    <dbl> 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, …
    $ spp_comp        <fct> 4_13, 4_13, 4_13, 4_6, 4_6, 4_6, 4_3, 4_3, 4_3, 4_10, …
    $ climber_cutting <fct> No, No, No, No, No, No, No, No, No, No, No, No, No, No…
    $ year            <fct> 2000, 2005, 2010, 2000, 2005, 2010, 2000, 2005, 2010, …
    $ cover           <dbl> 72.12766, 73.93617, 77.17021, 73.47917, 77.41667, 78.0…
    $ gen_div         <fct> 4, 4, 4, 2, 2, 2, 2, 2, 2, 4, 4, 4, 4, 4, 4, 2, 2, 2, …
    $ canopy_type     <fct> Thick, Thick, Thick, Thick, Thick, Thick, Thin, Thin, …
    $ canopy_str      <fct> SMT, SMT, SMT, SMT, SMT, SMT, SM, SM, SM, T, T, T, T, …
    $ planting        <fct> Planted, Planted, Planted, Planted, Planted, Planted, …
    $ treatment       <fct> 4_spp, 4_spp, 4_spp, 4_spp, 4_spp, 4_spp, 4_spp, 4_spp…
    $ random          <fct> Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes, Yes,…
    $ pd              <dbl> 0.06551796, 0.06551796, 0.06551796, 0.04037708, 0.0403…
    $ fd              <dbl> 2.195097, 2.195097, 2.195097, 2.045044, 2.045044, 2.04…
    $ epoch           <chr> "1999 - 2001", "2003 - 2008", "2008 - 2012", "1999 - 2…

``` r
glimpse(landsat_new)
```

    Rows: 372
    Columns: 8
    Groups: year, treatment [15]
    $ year          <chr> "2000", "2000", "2000", "2000", "2000", "2000", "2000", …
    $ treatment     <fct> 0_spp, 0_spp, 0_spp, 0_spp, 0_spp, 0_spp, 0_spp, 0_spp, …
    $ plot          <fct> 20, 24, 26, 36, 47, 57, 68, 80, 89, 95, 108, 117, 5, 11,…
    $ num_pixels    <int> 50, 53, 56, 49, 50, 42, 44, 49, 48, 56, 56, 56, 56, 47, …
    $ pixels_not_48 <int> 0, 5, 8, 0, 0, 30, 0, 0, 22, 0, 2, 0, 3, 5, 2, 0, 0, 6, …
    $ pct_not_48    <dbl> 0.000000, 9.433962, 14.285714, 0.000000, 0.000000, 71.42…
    $ canopy_cover  <dbl> 100.00000, 90.56604, 85.71429, 100.00000, 100.00000, 28.…
    $ epoch         <chr> "1999 - 2001", "1999 - 2001", "1999 - 2001", "1999 - 200…

``` r
landsat_old_s <- 
  landsat_old %>% 
  select(plot, epoch, treatment, cover) %>% 
  rename(canopy_cover = cover) %>% 
  mutate(data = "old")

landsat_new_s <- 
  landsat_new %>% 
  ungroup() %>% 
  select(plot, epoch, treatment, canopy_cover) %>% 
  mutate(data = "new") 
  
old_v_new <- bind_rows(landsat_old_s, landsat_new_s)
```

## Plot

``` r
old_v_new %>% 
  ggplot(aes(y = canopy_cover, x = data)) +
  geom_jitter(alpha = 0.6, shape = 16) +
  facet_wrap(~epoch)
```

![](figures/2024-12-09_compare-raw/unnamed-chunk-11-1.png)

``` r
old_v_new %>% 
  ggplot(aes(x = epoch, y = canopy_cover, 
             colour = data, group = data)) +
  geom_point(position = position_jitterdodge(jitter.width = 0.1,
                                                       dodge.width = 1),
                       alpha = 0.4, shape = 16) +
  stat_summary(fun = mean, position = position_dodge(width = 0.5),
               size = 0.2) +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", 
               width = 0.3, position = position_dodge(width = 0.5)) +
  stat_summary(fun = mean, position = position_dodge(width = 0.5),
               geom = "path") 
```

![](figures/2024-12-09_compare-raw/unnamed-chunk-12-1.png)
