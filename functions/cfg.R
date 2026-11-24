
cfg_template = function(name = "mola",
                        scientificname = "Mola mola",
                        version = "v1.00",
                        bbox = colby_bbox(form = "vector")){
  
  #' Create a template configuration
  #' 
  #' @param name chr, the short easy name of the species (no spaces, weird characters or caps)
  #' @param scientificname chr, the formal display name for plots and reports
  #' @param bbox num, 4 element bounding box (xmin, ymin, xmax, ymax)
  #' @param version chr, version identifier
  #' @return configuration list
  
  cfg = list(species = "mola", 
             scientificname = "Mola mola", 
             version = "v1.00", 
             bbox = c(-74.9, -65, 38.8, 46), 
             obs_filter_fun = "mola_filter", 
             point_selection_fun = "basic_obs_and_background_selection", 
             covariates = list(names = c("depth", "month", "SST", "MLD", 
                                         "SSS", "Tbtm", "Sbtm", "U", "V"), 
                               transform_fun = "basic_covariate_transform",
                               log_me = c("depth", "Xbtm")),
             premodel = list(seed = NULL, 
                             split_frac = 0.2, 
                             nfolds = 5L,
                             offset: 0.0001,
                             strategy = "spatial_block_cv"), 
             model = list(glm = list(engine = "glm", mode = "classification", importance = "purity"), 
                          rf = list(engine = "ranger", mode = "classification"), 
                          btree = list(engine = "xgboost", mode = "classfication"), 
                          maxent = list(engine = "maxnet", mode = "classification")), 
             metrics = c("roc_auc", "tss_max"),
             tune_grid = list(resamples = "cv_tr_data", 
                              grid = 3L, 
                              verbose = TRUE))
  
  # copy over the user's stuff
  cfg$name = name[1]
  cfg$scientificname = scientificname[1]
  cfg$version = version[1]
  cfg$bbox = bbox
  
  cfg
}

