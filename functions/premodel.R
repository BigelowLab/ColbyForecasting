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
  # see https://github.com/EvolEcolGroup/tidysdm/issues/113#issuecomment-7112791973
  sbi <- rlang::inject(
    tidysdm::spatial_initial_split(
      data = x,
      prop = cfg$premodel$split_frac,
      strategy = !!rlang::sym(cfg$premodel$strategy)) )
  
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "data") |>
    make_path()
  ofile = file.path(path, sprintf("obsbkg_initial_split.Rds"))
  saveRDS(sbi, ofile)
  
  if (cfg$verbose) log_info("mapping initial split")
  gg = autoplot(sbi) +
    ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version)) 
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "images") |>
    make_path()
  ofile = file.path(path, "map_initial_split.png")
  ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  
  
  # training data only
  if (cfg$verbose) log_info("spatial cross-fold of training data only")
  tr_data = training(sbi)
  gcs = grid_cellsize(tr_data)
  go = grid_offset(tr_data) + cfg$premodel$offset
  cv_tr_data <- spatialsample::spatial_block_cv(tr_data,
                              v = cfg$premodel$nfolds,     
                              cellsize = gcs,
                              offset = go)
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "data") |>
    make_path()
  ofile = file.path(path, "obsbkg_cv_training_data.Rds")
  saveRDS(cv_tr_data, ofile)
  if (cfg$verbose) log_info("mapping cross-folded training data")
  gg = autoplot(cv_tr_data) +
    ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version)) 
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "images") |>
    make_path()
  ofile = file.path(path, "map_cv_training_data.png")
  ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  
  
  invisible(cfg)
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
