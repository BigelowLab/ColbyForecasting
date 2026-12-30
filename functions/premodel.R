split_model_data = function(cfg,
                            x = read_obsbkg_env(cfg)){
  #' Split data into (a) testing and training groups and then split the
  #' training data into N cross validated folds
  #' 
  #' @param cfg configuration list
  #' @param x data frame of obs and background points identified by 
  #'   "class" column
  #' @return the input configuration list
  set.seed(seed = cfg$premodel$seed)
  
  if (cfg$verbose) log_info("initial split into testing/training groups")
  
  nms = names(cfg$premodel$initial)
  init_strategy = nms[!(nms %in% "seed")]
  if (init_strategy == "spatial_initial_split"){
    # spatial_initial_split(data, prop, strategy, ...)
    # see https://github.com/EvolEcolGroup/tidysdm/issues/113#issuecomment-7112791973
    splinit = tidysdm::spatial_initial_split(x,
                                             cfg$premodel$initial[[init_strategy]]$prop,
                                             strategy = spatial_block_cv)
  } else {
    splinit = rsample::initial_split(data = x,
                                     prop = 1 - cfg$premodel$initial[[init_strategy]]$prop,
                                     strata = class)
  }
  
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "data") |>
    make_path()
  ofile = file.path(path, sprintf("obsbkg_initial_split.Rds"))
  saveRDS(splinit, ofile)
  
  if (cfg$verbose) log_info("mapping initial split")
  gg = map_initial_split(splinit, cfg, save_file = TRUE)
  
  
  # training data only
  if (cfg$verbose) log_info("cross-fold of training data only")
  
  tr_data = training(splinit)
  
  fold_strategy = names(cfg$premodel$folds)

  if (fold_strategy == "spatial_block_cv"){
    gcs = grid_cellsize(tr_data, n = cfg$premodel$folds[[fold_strategy]]$ngrid)
    go = grid_offset(tr_data) + cfg$premodel$folds[[fold_strategy]]$offset
    cv_tr_data <- spatialsample::spatial_block_cv(tr_data,
                                                  v = cfg$premodel$folds[[fold_strategy]]$nfolds,     
                                                  cellsize = gcs,
                                                  offset = go)
  } else {
    cv_tr_data = rsample::vfold_cv(tr_data,
                                   v = cfg$premodel$folds[[fold_strategy]]$nfolds,
                                   strata = cfg$premodel$folds[[fold_strategy]]$strata)
  }
  
 
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "data") |>
    make_path()
  ofile = file.path(path, "obsbkg_cv_training_data.Rds")
  saveRDS(cv_tr_data, ofile)
  
  if (cfg$verbose) log_info("mapping cross-folded training data")
  gg = map_cv_training_data(cv_tr_data, cfg, save_file = TRUE)
  
  invisible(cfg)
}

split_and_fold_data = function(cfg, x = read_obsbkg_env(cfg)){
  #' @rdname split_model_data
  split_model_data(cfg, x = x)
}


read_initial_split = function(cfg){
  #' Read the initial split data
  #' 
  #' @param cfg configuration list
  #' @return spatial_initial_split class object
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "data") 
  ifile = file.path(path, sprintf("obsbkg_initial_split.Rds"))
  readRDS(ifile)
}

read_cv_training_data = function(cfg){
  #' Read the cross validated blocked training data
  #' 
  #' @param cfg configuration list
  #' @return spatial_initial_split class object
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "data") 
  ifile = file.path(path, "obsbkg_cv_training_data.Rds")
  readRDS(ifile)
}

read_folds = function(cfg){
  #' @rdname read_cv_training_data
  read_cv_training_data(cfg)
}


map_initial_split = function(x, cfg, save_file = FALSE){
  #' Map and initial split of data
  #' 
  #' @param x split data (useable with [rsample::training()] and [rsample::testing()]
  #' @param cfg configuration_list
  #' @param save_file logical, if TRUE save an image
  #' @return ggplot2 object
  coast = read_coastline()
  if (inherits(x, 'initial_split')){
    d = dplyr::bind_rows(rsample::training(x) |>
                           dplyr::mutate(group = "training"),
                         rsample::testing(x) |>
                           dplyr::mutate(group = "testing"))
    gg = ggplot2::ggplot() + 
      ggplot2::geom_sf(data = coast,
                       color = "orange") + 
      ggplot2::geom_sf(data = d,
                       mapping = ggplot2::aes(color = class),
                       shape = 1,
                       size = 0.7,
                       alpha = 0.3) +
      ggplot2::facet_wrap(~group) + 
      ggplot2::labs(x = "longitude", y = "latitude",
                    title = sprintf("%s %s", cfg$scientificname, cfg$version))
      
  } else {
    gg = autoplot(x) +
      ggplot2::geom_sf(data = coast, color = "orange") + 
      ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version)) 
  }
  if (save_file){
    path = data_path(scientific_name(cfg$scientificname), cfg$version, "images") |>
      make_path()
    ofile = file.path(path, "map_initial_split.png")
    ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  }
  gg
}


map_cv_training_data = function(x, cfg, save_file = FALSE){
  #' Map cross-folded data
  #' 
  #' @param x split data (useable with [rsample::training()] and [rsample::testing()]
  #' @param cfg configuration_list
  #' @param save_file logical, if TRUE save an image
  #' @return ggplot2 object
  coast = read_coastline()

  if (inherits(x, "vfold_cv")){
    
    d = dplyr::rowwise(x) |>
      dplyr::group_map(
        function(row, key){
          dplyr::bind_rows(
            rsample::analysis(row$splits[[1]]) |>
              dplyr::mutate(fold = row$id),
            rsample::testing(row$splits[[1]]) |>
              dplyr::mutate(fold = row$id))
        }) |>
      dplyr::bind_rows()
    
    gg = ggplot2::ggplot() + 
      ggplot2::geom_sf(data = coast,
                       color = "orange") + 
      ggplot2::geom_sf(data = d,
                       mapping = ggplot2::aes(color = class),
                       shape = 1,
                       size = 0.7,
                       alpha = 0.3) +
      ggplot2::facet_wrap(~fold) + 
      ggplot2::labs(x = "longitude", y = "latitude",
                    title = sprintf("%s %s", cfg$scientificname, cfg$version))
    
    
  } else {
    gg = autoplot(x) +
      ggplot2::geom_sf(data = coast, color = "orange") + 
      ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version))
  }
  
  if (save_file){
    path = data_path(scientific_name(cfg$scientificname), cfg$version, "images") |>
      make_path()
    ofile = file.path(path, "map_cv_training_data.png")
    ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  }
  
  gg
}
