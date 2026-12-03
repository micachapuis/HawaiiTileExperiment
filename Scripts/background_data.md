Background Data
================
Micaela Chapuis
2026-10-08

## Load Libraries

``` r
library(tidyverse)
library(here)
library(patchwork)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(rnaturalearthhires)
```

## Load Data

``` r
sites <- read_csv(here("Data", "deployment_sites.csv"))
```

# Site Map

## Get Hawaii map

``` r
# get US states map data and filter for hawaii
hawaii <- ne_states(country = "united states of america", returnclass = "sf") %>% 
  filter(name == "Hawaii")
```

## Plot Site Map

``` r
oahu_map <- ggplot() +
  geom_sf(data=hawaii, fill = "darkseagreen", color = "white") +
  geom_point(data = sites, 
             aes(x = longitude, y = latitude, color = deployment_period, fill = deployment_period),
             shape = 21, #filled circle
             size = 5) + 
  geom_label(data = sites, 
            aes(x = longitude, y = latitude, label = site_name),
            hjust = 0.5, vjust = 1.5) +
  theme_minimal() +
  coord_sf(
    xlim = c(-158.3, -157.55), # longitude limits
    ylim = c(21.2, 21.75), # latitude limits
    expand = FALSE) + # removes padding around limits
  labs(x = "Longitude", y = "Latitude", fill = "Deployment", color = "Deployment") +
  scale_fill_manual(values = c("#ff6e49", "#78a0ff"), labels = c("Summer", "Winter")) +
  scale_color_manual(values = c("#99422b", "#486099"), labels = c("Summer", "Winter")) 

oahu_map
```

![](background_data_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
ggsave(here("Output", "oahu_deployment_sites.jpeg"))
```

    ## Saving 7 x 5 in image

``` r
hawaii_map <- ggplot() +
  geom_sf(data=hawaii, fill = "darkseagreen", color = "white") +
  geom_point(data = sites, 
             aes(x = longitude, y = latitude, color = deployment_period, fill = deployment_period),
             shape = 21, #filled circle
             size = 5) + 
  geom_label(data = sites, 
            aes(x = longitude, y = latitude, label = site_name),
            hjust = 0.5, vjust = 1.5) +
  theme_minimal() +
  coord_sf(
    xlim = c(-156.3, -154.7), # longitude limits
    ylim = c(20.4, 18.9), # latitude limits
    expand = FALSE) + # removes padding around limits
  labs(x = "Longitude", y = "Latitude", fill = "Deployment", color = "Deployment") +
  scale_fill_manual(values = c("#ff6e49", "#78a0ff"), labels = c("Summer", "Winter")) +
  scale_color_manual(values = c("#99422b", "#486099"), labels = c("Summer", "Winter")) 

hawaii_map
```

![](background_data_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
ggsave(here("Output", "hawaii_deployment_sites.jpeg"))
```

    ## Saving 7 x 5 in image

``` r
oahu_map + hawaii_map + 
  plot_layout(guides = 'collect') + 
  plot_layout(axis_titles = "collect") +
  plot_annotation(tag_levels = 'A')
```

![](background_data_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
ggsave(here("Output", "deployment_sites.jpeg"), height = 5, width = 12)
```
