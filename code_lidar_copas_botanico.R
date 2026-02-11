
library(lidR) # readLAS & plot

## BOTANICO #### 
mosaico.botanico <- catalog("2catalog_botanico")
summary(mosaico.botanico) # shows among other things the density of pulses and points
plot(mosaico.botanico) # simple scheme of location of datasets 
carbayeda <- clip_circle(mosaico.botanico, 288115, 4821807, radius = 50)
plot(carbayeda, backend="lidRviewer") # default = Z
todo.botanico <- clip_rectangle(mosaico.botanico, 287676,4821673, 288937,4822128)  
plot(todo.botanico, bg="white") 
# opens a 3D rgl device that allows zooming, panning and spinning the view.
plot(todo.botanico, backend="lidRviewer")

# reports the condition of the dataset 
las_check(todo.botanico) 
str(todo.botanico@data)
summary(todo.botanico)

browseURL("https://www.asprs.org/wp-content/uploads/2010/12/LAS_Specification.pdf")
hist(todo.botanico$Classification)

todo.botanico.nobuild <- todo.botanico[todo.botanico$Classification != 6]
hist(todo.botanico.nobuild$Classification)

### 1 - normalize #### 
todo.botanico.norm <- normalize_height(todo.botanico, tin())
summary(todo.botanico.norm$Z)
las_check(todo.botanico.norm)
todo.botanico.norm <- filter_poi(todo.botanico.norm, Z >= 0) # removing <0 errors
plot(todo.botanico.norm, bg = "white")

### 2 - canopy height model (CHM) ####
# using point-to-raster algorithm 
dosel.modelo1 <- rasterize_canopy(todo.botanico.norm, res=1, p2r(subcircle = 0.2), pkg="terra")
plot(dosel.modelo1, col = height.colors(50))
# plot_dtm3d(dosel.modelo1)

#### smoothing the CHM 
fill.na <- function(x, i=5) { if (is.na(x)[i]) { return(mean(x, na.rm = TRUE)) } 
  else { return(x[i]) }}
w <- matrix(1, 3, 3)
dosel.modelo1.relleno <- terra::focal(dosel.modelo1, w, fun = fill.na)
dosel.modelo1.suavizado <- terra::focal(dosel.modelo1, w, fun = mean, na.rm = TRUE)

# plot(dosel.modelo1, col = height.colors(50))
# plot(dosel.modelo1.filled, col = height.colors(50))
plot(dosel.modelo1.suavizado, col = height.colors(50))
# terra::writeRaster(dosel.modelo1.smoothed, "dosel.modelo1.tif", overwrite=T)

### 3- individual tree detection ####
# based on local maximum filter applied to CHM
# browseURL("https://r-lidar.github.io/lidRbook/itd-its.html") # 7.1.3
copas.p2r.02 <- locate_trees(dosel.modelo1.suavizado, lmf(ws = 10)) # larger ws less trees
plot(dosel.modelo1.suavizado, col = height.colors(50))
plot(sf::st_geometry(copas.p2r.02), add = TRUE, pch = 3)

### 4- individual tree segmentation ####
# segmentation based on the point cloud
segmentos <- dalponte2016(dosel.modelo1.suavizado, copas.p2r.02)
arboles <- segment_trees (todo.botanico.norm, segmentos) # Individual tree segmentation
str(arboles@data)
trees <- filter_poi(trees, !is.na(treeID)) # removing non-trees
summary(arboles$Z)
plot(arboles, size = 4, color = "treeID", backend="lidRviewer") # visualize trees
solo.arboles <- filter_poi(arboles, treeID != "NA" )
plot(solo.arboles, size = 4, color = "treeID", backend="lidRviewer")
# plot(trees, color = "treeID", pal = pastel.colors(347), size = 1, bg="black")

# extracting and plotting a single tree
okaliton <- filter_poi(arboles, treeID == 747)
plot(okaliton, size = 6, bg = "white", color = "Z", backend="lidRviewer")
summary(okaliton)

summary(okaliton@data$Z)

### 5 - metrics ####
#### tree-level metrics ####
Z.media.arbol <- crown_metrics(arboles, func = ~mean(Z))
#Z.media.arbol.data <- Z.media.arbol@data
Z.media.arbol$zmedia <- Z.media.arbol$V1
Z.media.arbol$V1 <- NULL
View(Z.media.arbol)

Z.max.arbol <- crown_metrics(arboles, func = ~max(Z))
Z.max.arbol$zmax <- Z.max.arbol$V1
Z.max.arbol$V1 <- NULL

Z.sd.arbol <- crown_metrics(arboles, func = ~sd(Z))
Z.sd.arbol$zsd <- Z.sd.arbol$V1
Z.sd.arbol$V1 <- NULL

n.retornos <- crown_metrics(arboles, func = ~length(ReturnNumber))
n.retornos$nretornos <- n.retornos$V1
n.retornos$V1 <- NULL

arboles.metrica <- cbind(Z.media.arbol, Z.max.arbol, Z.sd.arbol, n.retornos)
arboles.metrica <- arboles.metrica[,c(1,2,4,6,8,9)]
head(arboles.metrica)

arboles.metrica.2 <- crown_metrics(arboles, func = .stdmetrics)

parcelas <- sf::st_read("parcelas.shp", quiet = TRUE)
metricas <- plot_metrics(todo.botanico.norm, func = .stdmetrics, parcelas, radius = 20)
head(metricas)
