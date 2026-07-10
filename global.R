# global ----

library(shiny);   # app framework
library(dplyr);   # data manipulation
library(ggplot2); # plotting
library(ggforce); # data-unit circles
library(orbitr);  # orbital simulation

options(max.print = 1000);

.rndseed <- 5001;
set.seed(.rndseed);

solar_radius_m <- 695700000;
earth_radius_m <- 6371000;
moon_radius_m0 <- 1737000;
au_m <- distance_earth_sun;
search_duration_days <- 600;
display_duration_days <- 30;
pre_eclipse_days <- 3;
terminator_margin_deg <- 10;

sky_x_lim <- 30;
sky_y_lim <- 15;