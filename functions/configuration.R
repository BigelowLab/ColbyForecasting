new_version = function(cfg){
  #' Create a new version directory given a configuration list
  #' 
  #' @param cfg configuration list
  #' @return the input configuration list
  
  path = version_path(cfg)
  if (dir.exists(path)){
    resp = menu(c("overwrite the exisiting directory", "cancel"), 
                title = sprintf("That version already exists! %s %s",
                                scientific_name(cfg$scientificname),
                                cfg$version),
                graphics = TRUE)
    if (resp <= 1) {
      message("new version not created")
      return(cfg)
    }
  }
  
  ok = make_path(path)
  ok = make_path(version_path(cfg, "data")) |> make_path()
  ok = make_path(version_path(cfg, "images")) |> make_path()
  write_configuration(cfg) |>
    invisible()
}

cfg_template = function(name = "mola",
                        scientificname = "Mola mola",
                        version = "v1.00",
                        notes = "none",
                        verbose = TRUE,
                        bbox = colby_bbox(form = "vector")){
  
  #' Create a template configuration
  #' 
  #' @param name chr, the short easy name of the species (no spaces, weird characters or caps)
  #' @param scientificname chr, the formal display name for plots and reports
  #' @param version chr, the version identifier
  #' @param notes chr one or more lines of notes
  #' @param verbose logical, if TRUE then output helpful messages
  #' @param bbox num, 4 element bounding box (xmin, ymin, xmax, ymax)
  #' @return configuration list
  
  cfg = list(species = "mola", 
             scientificname = "Mola mola", 
             version = "v1.00", 
             notes = list(notes),
             verbose = verbose,
             bbox = list(xmin = -74.9, xmax = -65, ymin = 38.8, ymax = 46), 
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
             model = list(glm = list(engine = "glm", 
                                     fun = "parsnip::logistic_reg",
                                     mode = "classification", 
                                     importance = "purity"), 
                          rf = list(engine = "ranger", 
                                    fun = "parsnip::rand_forest",
                                    importance = "impurity",
                                    mode = "classification"), 
                          btree = list(engine = "xgboost", 
                                       fun = "parsnip::boost_tree",
                                       mode = "classification"), 
                          maxent = list(engine = "maxnet", 
                                        fun = "tidysdm::maxent",
                                        mode = "classification")), 
             metrics = c("roc_auc", "tss_max" ),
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

read_configuration = function(scientificname = "Mola mola",
                              version = "v1.00",
                              path = data_path(scientific_name(scientificname), version)){
  
  #' Given a version identifier, read a configuration
  #' 
  #' @param scientificname str species name
  #' @param version chr the version identifier (defaults to "v1.00")
  #' @param path chr you personal model data path (defaults to `data_path(scientific_name(scientificname))`)
  #' @return configuration list
  
  filename = file.path(path, "config.yaml")
  yaml::read_yaml(filename)
}

read_config = function(...){
  #' @rdname read_configuration
  read_configuration(...)
}


write_configuration = function(cfg){
  #' @rdname read_configuration
  if (!"version" %in% names(cfg)) stop("input config must have version element")
  
  path = data_path(scientific_name(cfg$scientificname), cfg$version) |> make_path()
  
  filename = file.path(path, "config.yaml")
  ok = yaml::write_yaml(cfg, filename)
  cfg
}

write_config = function(...){
  #' @rdname read_configuration
  write_configuration(...)
}
