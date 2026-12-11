#' ---
#' title: "00_generate_at_risk_pop_raster_functions"
#' author: "K Joshi"
#' 
#' ---
#' 
#' Overview: 
#' =========
#' 
#' Overlay occurrence raster on pop raster to identify at risk population. 
#'  
#' Timeline:
#' =========
#' 17-02-2026: Initial commit. 


#----- Align population and occurrence rasters
align_pop_occ_raster_res <- function(pop_raster, occurrence_raster){
  
  # Check raster resolution 
  Pop_res <- res(pop_raster)
  occurrence_res <- res(occurrence_raster)
  
  res_ratio <-  unique(occurrence_res) / unique(Pop_res)
  
  if(res_ratio[[1]] < 1){
    stop("Occurrence raster has lower resolution than population raster. Find higher res pop raster.")
  }
  
  if(res_ratio[[1]] > 1){
    pop_raster <- terra::aggregate(pop_raster, fact = round(res_ratio[[1]]), fun = "sum")
    print(paste0("Pop raster aggregated ", round(res_ratio[[1]]), " fold to same resolution as occurrence raster."))
  } 
  
  if(!identical(round(occurrence_res), round(res(pop_raster)))){
    stop("Population raster aggregation to same resolution as DENV occurrence raster has failed - REVIEW.")}
  
  return(list(pop_raster, occurrence_raster))
}

align_pop_occ_raster_CRS <- function(pop_raster, occurrence_raster){
  
  # Check CRS + reset if necessary
  pop_CRS <- st_crs(pop_raster)
  occurrence_CRS <- st_crs(occurrence_raster)
  
  if(identical(pop_CRS, occurrence_CRS)){
    print("Rasters have identical CRSes. No alignment needed")
    return(list(pop_raster, occurrence_raster))
  }
  
  if(!identical(pop_CRS, occurrence_CRS)){
    pop_raster <- st_set_crs(pop_raster, occurrence_CRS)
  }
  
  if(!identical(st_crs(pop_raster), occurrence_CRS)){
    stop("CRS alignment of pop and occurrence rasters failed - REVIEW.")
  } else if(identical(st_crs(pop_raster), occurrence_CRS)){
    print("Pop raster CRS set as equal to occurrence raster CRS.")
    return(list(pop_raster, occurrence_raster))
  }
}

align_pop_occ_raster_ext <- function(pop_raster, occurrence_raster){
  
  #--- Check extent 
  pop_ext <- ext(pop_raster)
  occurrence_ext <- ext(occurrence_raster)
  
  if(identical(pop_ext, occurrence_ext)){
    print("Extent of pop and occurrence raster equal.")
    return(list(pop_raster, occurrence_raster))
  } 
  
  ext_ratio <- pop_ext / occurrence_ext
  
  if(sum(ext_ratio > 1) == 2){
    # Pop raster ext > occurrence raster extent
    occurrence_raster <- resample(occurrence_raster, pop_raster, method = "near")
    print("Pop raster has larger extent than occurrence raster. Occurrence raster extent increased.")
    return(list(pop_raster, occurrence_raster))
  }
  
  if(sum(ext_ratio < 1) == 2){
    # Occurrence raster ext > pop raster extent
    pop_raster <- resample(pop_raster, occurrence_raster, method = "near")
    print("Occurrence raster has larger extent than pop raster. Occurrence raster extent increased.")
    return(list(pop_raster, occurrence_raster))
  }
  
  if(sum(ext_ratio == 1) == 2){
    # Identical extents
    print("Extent of pop and occurrence raster equal.")
    return(list(pop_raster, occurrence_raster))
  }
  if(sum(ext_ratio < 1) == 1){
    stop("Different extents in x and y axes. Review.")
  }
  
}

align_pop_occ_raster <- function(raster_list) {
  
  # 1. Align resolution
  aligned_res_rasters <- align_pop_occ_raster_res(raster_list$pop_raster, raster_list$occurrence_raster)
  
  # 2. Align CRS
  aligned_crs_rasters <- align_pop_occ_raster_CRS(aligned_res_rasters[[1]], aligned_res_rasters[[2]])
  
  # 3. Align extent
  aligned_ext_rasters <- align_pop_occ_raster_ext(aligned_crs_rasters[[1]], aligned_crs_rasters[[2]])
  
  names(aligned_ext_rasters) <- c("pop_raster", "occurrence_raster")
  
  # Return the result
  print("Alignment complete.")
  return(aligned_ext_rasters)
}

#----- Overlay pop and occurrence rasters to extract at risk pop
aggregate_at_risk_pop_to_template <- function(at_risk_pop_raster, template_raster){
  
  template_cells <- terra::as.polygons(template_raster)
  template_cells_sf <- sf::st_as_sf(template_cells)
  
  template_cells_sf$pop_weight <- exactextractr::exact_extract(
    at_risk_pop_raster,
    template_cells_sf,
    fun = "sum"
  )
  
  pop_weight_raster <- template_raster
  terra::values(pop_weight_raster) <- template_cells_sf$pop_weight
  pop_weight_raster <- terra::ifel(is.na(pop_weight_raster), 0, pop_weight_raster)
  
  print("At-risk population raster aggregated to climate template grid.")
  return(pop_weight_raster)
}

overlay_pop_occ_rasters <- function(pop_raster, occurrence_raster){
  
  #--- Overlay rasters
  pop_at_risk_rast <- mask(pop_raster, occurrence_raster, maskvalue = 0, updatevalue = 0)
  
  print("Occurrence raster overlaid on population raster.")
  return(pop_at_risk_rast)
}
