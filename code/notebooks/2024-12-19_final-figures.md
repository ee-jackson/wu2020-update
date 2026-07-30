# Create final figures
eleanorjackson
2026-07-29

I’m going to try and recreate Figure 5 from [Wu *et al.*
2020](https://doi.org/10.1016/bs.aecr.2020.01.005) using the data from
[Veryard *et al* 2023](https://doi.org/10.1126/sciadv.adf0938) (which
should be the same as the Landsat data used by [Wu *et al.*
2020](https://doi.org/10.1016/bs.aecr.2020.01.005)), and then using the
new Landsat data from Toby.

``` r
library("tidyverse")
library("here")
library("patchwork")
library("terra")
library("sf")
```

# Get old data

``` r
landsat_v <-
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

# Get new data

(Toby’s code)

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
```

``` r
landsat_sbe_summary <- 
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
  mutate(treatment = fct_relevel(treatment, rev))  %>% 
  rename(cover = canopy_cover)
```

# Make plots

``` r
make_panel_jitter <- function(data, grouping) {
  
  data %>%
    ggplot(aes(
      x = epoch,
      y = cover,
      colour = .data[[grouping]],
      fill = .data[[grouping]],
      group = .data[[grouping]]
    )) +
    geom_point(
      position = position_jitterdodge(jitter.width = 0.1, dodge.width = 0.7),
      alpha = 0.4,
      shape = 16
    ) +
    stat_summary(fun = mean,
                 geom = "point",
                 position = position_dodge(width = 0.3),
                 size = 1.5,
                 shape = 21) +
    stat_summary(
      fun.data = mean_cl_normal,
      geom = "errorbar",
      width = 0.3,
      position = position_dodge(width = 0.3),
    ) +
    stat_summary(fun = mean,
                 geom = "path",
                 position = position_dodge(width = 0.3)
                 ) +
    labs(y = "Canopy cover") +
    theme(legend.title = element_blank())
  
}
```

``` r
make_panel_dots <- function(data, grouping, ylims) {
  
  data %>%
    ggplot(aes(
      x = epoch,
      y = cover,
      colour = .data[[grouping]],
      fill = .data[[grouping]],
      group = .data[[grouping]]
    )) +
    ggdist::geom_dots(
      side = "both", layout = "swarm",
      alpha = 0.25, 
      scale = 0.75,
      position = position_dodge(width = 1),
      binwidth = unit(0.015, "npc")
    ) +
    stat_summary(fun = mean,
                 geom = "point",
                 position = position_dodge(width = 0.4),
                 size = 1) +
    stat_summary(
      fun.data = mean_cl_normal,
      geom = "errorbar",
      width = 0.3,
      position = position_dodge(width = 0.4)
    ) +
    stat_summary(fun = mean,
                 geom = "path",
                 position = position_dodge(width = 0.4)
                 ) +
    labs(y = "Canopy cover",
         x = "Epoch") +
    theme(legend.title = element_blank()) +
    scale_y_continuous(breaks = seq(0, 100, by = 10)) + 
    coord_cartesian(ylim = ylims, 
                    clip = "on", 
                    expand = FALSE) 
  
}
```

## Old data panels

``` r
p1 <- 
  landsat_v %>% 
  mutate(enriched =
           case_when(
             treatment == "0_spp" ~ "unenriched",
             .default = "enriched"
           )) %>% 
  make_panel_dots(grouping = "enriched", ylims = c(67, 83)) +
  theme(legend.title = element_blank(),
        legend.position = "none") +
  ggtitle("Data from Wu et al. 2020")

p2 <- 
  landsat_v %>% 
  filter(treatment != "0_spp") %>% 
  mutate(mixture =
           case_when(
             treatment == "1_spp" ~ "monoculture",
             .default = "mixture"
           )) %>% 
  make_panel_dots(grouping = "mixture", ylims = c(67, 83)) +
  theme(legend.title = element_blank(),
        legend.position = "none")

p3 <- 
  landsat_v %>% 
  filter(treatment == "4_spp" |
           treatment == "16_spp" ) %>% 
  mutate(treatment =
           case_when(
             treatment == "4_spp" ~ "4 species\nmixture",
             treatment == "16_spp" ~ "16 species\nmixture"
           )) %>% 
  make_panel_dots(grouping = "treatment", ylims = c(67, 83)) +
  theme(legend.title = element_blank(),
        legend.position = "none")

p4 <- 
  landsat_v %>% 
  filter(treatment == "16_cut" |
           treatment == "16_spp" ) %>% 
  mutate(treatment =
           case_when(
             treatment == "16_cut" ~ "16 species mixture\nwith climber cutting",
             treatment == "16_spp" ~ "16 species mixture\nwithout climber cutting"
           )) %>% 
  mutate(treatment = fct_relevel(treatment, base::rev)) %>% 
  make_panel_dots(grouping = "treatment", ylims = c(67, 83)) +
  theme(legend.title = element_blank(),
        legend.position = "none")
```

## New data panels

``` r
p5 <- 
  landsat_sbe_summary %>% 
  mutate(enriched =
           case_when(
             treatment == "0_spp" ~ "unenriched",
             .default = "enriched"
           )) %>% 
  make_panel_dots(grouping = "enriched", ylims = c(15, 105)) +
  ggtitle("Current Landsat data")

p6 <- 
  landsat_sbe_summary %>% 
  filter(treatment != "0_spp") %>% 
  mutate(mixture =
           case_when(
             treatment == "1_spp" ~ "monoculture",
             .default = "mixture"
           )) %>% 
  make_panel_dots(grouping = "mixture", ylims = c(15, 105)) 

p7 <- 
  landsat_sbe_summary %>% 
  filter(treatment == "4_spp" |
           treatment == "16_spp" ) %>% 
  mutate(treatment =
           case_when(
             treatment == "4_spp" ~ "4 species\nmixture",
             treatment == "16_spp" ~ "16 species\nmixture"
           )) %>% 
  make_panel_dots(grouping = "treatment", ylims = c(15, 105)) 

p8 <- 
  landsat_sbe_summary %>% 
  filter(treatment == "16_cut" |
           treatment == "16_spp" ) %>% 
  mutate(treatment =
           case_when(
             treatment == "16_cut" ~ "16 species mixture\nwith climber cutting",
             treatment == "16_spp" ~ "16 species mixture\nwithout climber cutting"
           )) %>% 
  mutate(treatment = as.factor(treatment)) %>% 
  mutate(treatment = fct_relevel(treatment, base::rev)) %>%  
  make_panel_dots(grouping = "treatment", ylims = c(15, 105)) 
```

### With free y-axis

``` r
all_data_fig <- 
  (p1 + p5) /
  (p2 + p6) /
  (p3 + p7) /
  (p4 + p8) +
  plot_annotation(
    tag_levels = list(c("a", "e", "b", "f", "c", "g", "d", "h"))
  ) +
  plot_layout(widths = 1) &
  coord_cartesian(ylim = NULL)

ggsave(plot = all_data_fig,
       filename = here::here("output","figures","all_data_fig_freey_dots.png"),
       width = 8, height = 10, units = "in")
```

### With coord_cartesian

``` r
all_data_fig <- 
  (p1 + p5) /
  (p2 + p6) /
  (p3 + p7) /
  (p4 + p8) +
  plot_annotation(
    tag_levels = list(c("a", "e", "b", "f", "c", "g", "d", "h"))
  ) +
  plot_layout(widths = 1)

ggsave(plot = all_data_fig,
       filename = here::here("output","figures","all_data_fig_dots.png"),
       width = 8, height = 10, units = "in")
```
