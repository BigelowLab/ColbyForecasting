new_version = function(cfg, overwrite = FALSE){
  #' Create a new version directory given a configuration list
  #' 
  #' @param cfg configuration list
  #' @param overwrite logical, if TRUE then overwrite, otherwise ask the user
  #' @return the input configuration list
  
  path = version_path(cfg)
  if (dir.exists(path) && !overwrite){
    if(interactive()){
      resp = menu(c("overwrite the exisiting directory", "cancel"), 
                  title = sprintf("That version already exists! %s %s",
                                  scientific_name(cfg$scientificname),
                                  cfg$version),
                  graphics = TRUE)
    } else {
      resp = 1
    }
    
    if (resp != 1) {
      message(sprintf("new version not created %s %s",
                      scientific_name(cfg$scientificname),
                      cfg$version))
      return(cfg)
    } else {
      message(sprintf("overwriting existing version %s %s",
                     scientific_name(cfg$scientificname),
                     cfg$version))
    }
  }
  
  ok = make_path(path)
  ok = make_path(version_path(cfg, "data")) |> make_path()
  ok = make_path(version_path(cfg, "images")) |> make_path()
  write_configuration(cfg) |>
    invisible()
}

cfg_template = function(species = "mola",
                        scientificname = "Mola mola",
                        version = "v1.00",
                        notes = "none",
                        verbose = TRUE,
                        bbox = colby_bbox(form = "vector"),
                        models = c("glm", "rf", "xgboost", "lightgbm", "maxent"),
                        initial = c("basic", "spatial")[1],
                        fold = c("basic", "spatial")[2]){
  
  #' Create a template configuration
  #' 
  #' @param species chr, the short easy name of the species (no spaces, weird characters or caps)
  #' @param scientificname chr, the formal display name for plots and reports
  #' @param version chr, the version identifier
  #' @param notes chr one or more lines of notes
  #' @param verbose logical, if TRUE then output helpful messages
  #' @param bbox num, 4 element bounding box (xmin, ymin, xmax, ymax)
  #' @param models chr, one or more models to retain
  #' @param initial chr, one sampling style - either "basic" or "spatial"
  #' @param fold chr, once cross-fold sampling style - either "basic" or "spatial"
  #' @return configuration list
  
  cfg = yaml::read_yaml(data_path("config", "template.yaml"))
  
  # copy over the user's stuff
  cfg$species = species[1]
  cfg$scientificname = scientificname[1]
  cfg$version = version[1]
  cfg$bbox = bbox
  
  # models?
  cfg$model = cfg$model[models]
  
  # initial split?
  if (tolower(initial[1]) == "spatial"){
    cfg$premodel$initial$initial_split = NULL
  } else {
    cfg$premodel$initial$spatial_initial_split = NULL
  }
  if (tolower(fold[1]) == "spatial"){
    cfg$premodel$folds$vfold_cv = NULL
  } else {
    cfg$premodel$folds$spatial_block_cv = NULL
  }
  
  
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
  cfg |>
    invisible()
}

write_config = function(...){
  #' @rdname read_configuration
  write_configuration(...) |>
    invisible()
}
