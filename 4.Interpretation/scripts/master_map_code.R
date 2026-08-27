# NOT PART OF THE PIPELINE (as of the 2026 update).
#
# interpretshifts_*.Rmd sources only master_plot_code.R and helpers.R, not this
# file. It is kept for reference because the maps it themes were once part of the
# public release. It will NOT run as-is: maptools, rgeos and rgdal were all
# retired and removed from CRAN in October 2023. Rewriting against sf/terra is
# the path forward if we want these maps back.
#

#libraries
library(ggplot2)
library(maptools)   #plotting
library(rgeos)      #simplifying geometry
library(rgdal)      #projecting
library(spdep)      #spatial statistics
library(ggsn)       #scale bars
library(raster)


#color scales
library(viridis)
library(scales)
library(RColorBrewer)
library(shadowtext)

#some common projections
customproj <- list()
customproj$unproj <- CRS("+proj=longlat +datum=WGS84") #default WGS84 projection
customproj$afghanistan <- CRS("+init=epsg:32642")

#ggplot themes
if(!exists("customtheme")) customtheme <- list() #create a theme object if it doesn't exist already (i.e. from basic plots)
customtheme$map <- function() {theme(
    panel.border = element_blank(),
    axis.title.x=element_blank(),
    axis.text.x=element_blank(),
    axis.ticks.x=element_blank(),
    axis.title.y=element_blank(),
    axis.text.y=element_blank(),
    axis.ticks.y=element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = 'white')) }
