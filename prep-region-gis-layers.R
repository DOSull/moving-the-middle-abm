library(terra)
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(strex)
library(qgisprocess)
library(units)

# specify folder name for catchment data, this should have a src subfolder 
# containing landuse.shp, parcels.shp, and catchment.shp datasets
region         <- "Oreti"

region_folder  <- str_glue("{spatial_folder}/{region}")
src_folder     <- str_glue("{region_folder}/src")

# a lookup from farm type descriptions to numeric codes
# 0 = crop, 1 = dairy, 2 = forestry, 3 = snb, 1000 = not farmed
# this table might need additional landuse descriptions added if they
# show up in further files - not landuses are all lower case
landuse_lookup <- read.csv(str_glue("{spatial_folder}/landuse-codes.csv"))
names(landuse_lookup)[1] <- landuse_varname

# a single polygon for the catchment
catchment <- st_read(str_glue("{src_folder}/catchment.shp")) |>
  st_make_valid() |>
  st_transform(2193)

min_farm_size      <- 50e4        # in sq.metres
min_parcel_size    <- 1e4
farm_owner_varname <- "owners"    # can be NULL if no owner data available
landuse_varname    <- "NZFARM_LU" # NZFARM_LU or FarmType
cellsize           <- 400         # metres - increments of 100

spatial_folder <-
  "/Users/david/Documents/work/mwlr-moving-the-middle/abm/data/spatial"

# source parcels data
parcels_src <- st_read(str_glue("{src_folder}/parcels.shp")) |>
  st_make_valid() |>
  st_transform(2193)

# if owners data is available dissolved based on it
# use qgis_process for speed vs dplyr::group_by
if (!is.null(farm_owner_varname)) {
  parcels_src <- parcels_src |>
    select(all_of(farm_owner_varname)) |>
    qgis_run_algorithm_p(
      "native:dissolve", FIELD = "owners", SEPARATE_DISJOINT = TRUE) |>
    st_as_sf() |>
    select(-all_of(farm_owner_varname))
}

# trim to the catchment and remove small farms
parcels_src <- parcels_src |>
  select() |>
  st_set_geometry("geometry") |>  # for consistency
  st_intersection(catchment) |>
  mutate(area = st_area(geometry)) |>
  filter(area >= as_units(min_farm_size, "m^2")) |>
  select(-area) 

# bbox for trimming the landuse data
parcels_bb <- parcels_src |>
  st_buffer(100) |>
  st_bbox() |>
  st_as_sfc() |>
  as.data.frame() |>
  st_sf()

# get LUC from LRIS clipped by parcels
luc_src <- st_read(
  str_glue("{spatial_folder}/nzlri-land-use-capability-2021.gpkg")) |>
  select(nzcu) |>
  st_intersection(parcels_bb) |>
  separate_wider_position(nzcu, widths = c(2, LUC = 1), too_many = "drop") |>
  filter(str_can_be_numeric(LUC)) |>
  mutate(LUC = as.numeric(LUC)) |>
  st_as_sf() |>
  st_set_geometry("geometry")

# join land use codes - note conversion of landuse variable to lower case
landuse_src <- st_read(str_glue("{src_folder}/landuse.shp")) |>
  st_transform(2193) |>
  select(all_of(landuse_varname)) |> 
  mutate_at(vars(landuse_varname), tolower) |>
  left_join(landuse_lookup) |>
  select(LANDUSE)

# make basic geometry of parcels
parcels <- parcels_src |>
  st_join(landuse_src, largest = TRUE) |>
  mutate(area = st_area(geometry)) |>
  filter(area > as_units(min_parcel_size, "m^2")) |>
  mutate(ID = row_number(), STR_ID = as.character(ID)) |>
  select(-area, -LANDUSE)

parcels |> st_write(str_glue("{region_folder}/parcels.shp"), delete_dsn = TRUE)

bb <- parcels_src |> st_bbox()

w <- bb[3] - bb[1]
h <- bb[4] - bb[2]
xc <- (bb[1] + bb[3]) / 2
yc <- (bb[2] + bb[4]) / 2

nc <- ceiling(w / cellsize)
nr <- ceiling(h / cellsize)

w_actual <- cellsize * nc
h_actual <- cellsize * nr

bb_r <- ext(c(xc - w_actual / 2,
              xc + w_actual / 2,
              yc - h_actual / 2,
              yc + h_actual / 2))

template_r <- rast(bb_r, res = cellsize, crs = st_crs(parcels)$wkt)

luc_src |>
  st_intersection(catchment) |>
  as("SpatVector") |>
  rasterize(template_r, field = "LUC", fun = "min") |> # plot()
  writeRaster(
    str_glue("{region_folder}/luc.asc"),
    overwrite = TRUE, filetype = "AAIGrid", NAflag = -9999)

landuse_src |> 
  st_intersection(catchment) |>
  as("SpatVector") |>
  rasterize(template_r, field = "LANDUSE", fun = "min") |> # plot()
  writeRaster(
    str_glue("{region_folder}/landuse.asc"),
    overwrite = TRUE, filetype = "AAIGrid", NAflag = -9999)

  
