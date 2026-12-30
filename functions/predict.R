build_prediction = function(cfg,
                            what = c("PRESENT-PRESENT-mon",
                                     "RCP85-2055-mon",
                                     "RCP85-2075-mon")){
  #' Build a prediction raster set
  #' 
  #' @param cfg configuration list
  #' @param what chr, the scenario-year-interval combo
  #' @return the input configuration list
  
  # read in the fits
  if (cfg$verbose) log_info("reading workflows")
  wflow = read_workflow(cfg)
  ss = strsplit(what, "-", fixed = TRUE)
  
  if (cfg$verbose) log_info("reading covariate data")
  DB = env_database()
  
  if (cfg$verbose) log_info("building and saving predictions")
  
  plot_one = function(s, db = DB){
    wh = paste(s, collapse = "-")
    if (cfg$verbose) log_info("predicting %s", wh)
    db =  db |>
      dplyr::filter(.data$scenario == toupper(s[1]),
                    .data$year == toupper(s[2]),
                    .data$interval == tolower(s[3]),
                    .data$var %in% cfg$covariates$names)
    ix = c("month", "depth") %in% cfg$covariates$names 
    if (any(ix)){
      add = c("month", "depth")[ix]
    } else {
      add = NULL
    }
    
    env = read_env_vars(db, add = add, log_me = cfg$covariates$log_me)
    
    filename = version_path(cfg, "data",
                            sprintf("prediction_%s.Rds", wh))
    
    pp = predict_stars(wflow, env)
    #names(pp) <- strsplit(names(pp), "_", fixed = TRUE) |>
    #  sapply("[[", 2)
    pp = write_prediction(pp, cfg, what = wh)
    
    
    
    obs = read_obsbkg(cfg) |>
      dplyr::filter(class == "presence") |>
      dplyr::mutate(month = factor_month(.data$month))
      
    for (nm in names(pp)){
      gg = plot_prediction(pp[nm],
                           title = sprintf("%s %s %s",
                                           cfg$scientificname,
                                           cfg$version,
                                           nm),
                           points = obs) 
      filename = version_path(cfg, "images",
                              sprintf("prediction_%s_%s.png", 
                                      wh, nm)) 
      ggsave(filename, plot = gg,
             width = 8, height = 8)
    }
    pp
  }
  
  
  pp = lapply(ss, plot_one, db = DB)
  
 invisible(cfg)
}


build_difference = function(cfg,
                            what = c("PRESENT-PRESENT-mon",
                                     "RCP85-2055-mon",
                                     "RCP85-2075-mon")){
  #' Build a prediction raster set
  #' 
  #' @param cfg configuration list
  #' @param what chr, the scenario-year-interval combo
  #' @return the input configuration list
  #' 
  if (cfg$verbose) log_info("reading predictions")
  pp = sapply(what, function(w) read_prediction(cfg, what = w), simplify = FALSE)
  
  dd = lapply(seq(from = 2, to = length(pp)),
       function(i){
         if (cfg$verbose) log_info("differencing and saving: %s",
                                   sprintf("%s %s %s less %s",
                                           cfg$scientificname, 
                                           cfg$version,
                                           what[i], 
                                           what[1]))
         d = pp[[i]] - pp[[1]]
         for (nm in names(d)){
           
           gg = plot_prediction_difference(d[nm],
                                           title = sprintf("%s %s %s less %s",
                                                           cfg$scientificname, 
                                                           cfg$version,
                                                           what[i], 
                                                           what[1]))
           ofile = version_path(cfg, 
                                "images",
                                sprintf("difference_%s_%s_%s.png",
                                        what[i], 
                                        what[1],
                                        nm))
           ggsave(ofile, plot = gg,
                          width = 8, height = 8)
           d
         }
       })
  
  invisible(cfg) 
}

predict_table = function(wflow, newdata, type = "prob", threshold = 0.5, ...){
  
  #' Predict a classification from a table of new data
  #' 
  #' @param wflow a workflow object
  #' @param newdata table of new data including a `class` variable
  #' @param typ chr the type of prediction, by default "prob" - see `?predict.model_fit`
  #' @param threshold num the aribitray threshold used to define the outcome
  #' @param ... other arguments for `predict.model_fit`
  #' @return a table of predictions with the orginal class label
  
  lvls = levels(newdata$class)
  if (is.null(lvls)) lvls = class_levels()
  predict(wflow, newdata, type = type, ...) |>
    dplyr::mutate(.pred = if_else(.pred_presence >= threshold, lvls[1], lvls[2]) |>
                    factor(levels = lvls),
                  class = newdata$class)
}


get_response_type = function(name){
  
  #' A little function to accept a model name and return the
  #' appropriate value for the `type` argument to predict
  #'
  #' @param name str, the model specification name or engine name
  #' @return str, the appropriate value for response type
  switch(name,
         "logistic_reg" = "response",
         "glm" = "response",
         "rand_forest" = "response",
         "ranger" = "response",
         "boost_tree" = "response",
         "xgboost" = "response",
         "lightgbm" = "response",
         "maxnet" = "cloglog",
         "maxent" = "cloglog",
         stop("name not known: ", name))
} 

predict_stars = function(x, newdata, 
                         type = "prob", 
                         threshold = 0.5, 
                         ...){
  
  #' Predict a classification from stars object
  #' 
  #' @param x a workflow set table
  #' @param newdata stars data
  #' @param typ chr the type of prediction, by default "prob" - see `?predict.model_fit`
  #' @param threshold num the aribitray threshold used to define the outcome
  #' @param ... other arguments for `predict.model_fit`
  #' @return a stars object
  
  lvls = class_levels() # c("presence", "background")
  d = names(stars::st_dimensions(newdata))
  months = stars::st_get_dimension_values(newdata, 3)
  along = list(months) |>
    rlang::set_names(d[3])
  mask = read_mask()
  isna = is.na(mask[['mask']]) |> as.vector()
  ss = x |>
    dplyr::rowwise() |>
    dplyr::group_map(
      function(row, key){
        
        mtype = model_fit_spec(row)
        engine = get_workflow_engine(row$.workflow[[1]])
        #cat("mtype", mtype, "\n")
        model = row$.workflow[[1]] |>
          workflows::extract_fit_engine()
        
        s = lapply(seq_along(months),
                   function(imonth){
                     thismonth = dplyr::slice(newdata, "month", imonth)
                     
                     if (mtype == "boost_tree")  {
                       mat = thismonth |> as.data.frame(add_coordinates = FALSE) |>
                         as.matrix()
                       pred = suppressWarnings(predict(model, 
                                 mat,
                                 type = get_response_type(engine)))
                       pred[isna] <- NA
                       p = thismonth[1]
                       p[[1]][] <- pred
                     } else if (mtype == "rand_forest") {
                       p = predict(thismonth, model, type = get_response_type(engine))[1]
                     } else if (mtype == "logistic_reg"){
                       p = predict(thismonth, model, type = get_response_type(engine))
                     } else if (mtype %in% c("maxent", "maxnet") ){
                       p = predict(thismonth, model, type = get_response_type(engine))
                     } else {
                       stop("model type not known: ", mtype)
                     }
                      p |>
                       rlang::set_names(row$wflow_id)
                   }) |>
          bind_bands(along = along)
      }
    ) |>
    bind_attrs()
}

threshold_prediction = function(x, threshold = 0.5){
  
  #' Threshold a prediction map
  #' 
  #' @param x stars, a stars prediction map (habitat suitability index)
  #' @param threshold numeric, values in x at or above this value are considered
  #'   to be predicted presences
  #' @return a stars object with habitat suitability index converted to a binary class
  
  x |>
    dplyr::mutate(dplyr::across(dplyr::everything(),
                               ~factor(.x >= threshold[1],
                                       levels = c(FALSE, TRUE, NA),
                                       labels = c("absence", "presence", "land"),
                                       exclude = NULL)))
}



write_prediction = function(x, cfg, what = "unknown"){
  
  #' Save a prediction to file
  #' 
  #' @param x stars object with one or more time layers
  #' @param cfg configuration list
  #' @param what chr, the scenario-year-interval combo
  #' @return the input object x invisibly (also suitable for piping)
  
  stopifnot(inherits(x, "stars"))
  filename = version_path(cfg, "data",
                          sprintf("prediction_%s.Rds", what))
  saveRDS(x, filename)
  invisible(x)
}


read_prediction = function(cfg, what = c("PRESENT-PRESENT-mon",
                                         "RCP85-2055-mon",
                                         "RCP85-2075-mon",
                                         "RCP45-2055-mon",
                                         "RCP45-2075-mon")[1]){
  #' Read a prediction to file
  #' 
  #' @param cfg configuration list
  #' @param what chr, the scenario-year-interval combo
  #' @return stars object of predictions
  #' 
  filename = version_path(cfg, "data",
                          sprintf("prediction_%s.Rds", what))
  if (!file.exists(filename)) stop("file not found: ", filename)
  readRDS(filename)
}




plot_prediction = function(x, 
                           colors = c("magma",
                                      "inferno",
                                      "plasma",
                                      "viridis",
                                      "cividis",
                                      "rocket",
                                      "mako",
                                      "turbo")[1],
                           coast = read_coastline(),
                           coast_color = "white",
                           title = "Prediction Map",
                           points = NULL){
  
  #' Plot a single stars attribute (variable) over many months
  #' 
  #' @param x stars object with one or more months along the 'month' dimension
  #' @param colors str the name of the color table to use.  See 
  #'  details here https://ggplot2-book.org/scales-colour.html#sec-colour-continuous.
  #'  This is ignored is the data type is not numeric.
  #' @param coast sf coast line or NULL to skip
  #' @param coast_color str, the color to use for the coast line
  #' @param title str the title to apply to the plot
  #' @return a ggplot2 object
  
  
  
  if (inherits(x[[1]][1], "numeric")){
    gg = ggplot2::ggplot() +
      stars::geom_stars(data = x[1]) + 
      ggplot2::scale_fill_viridis_c(option = colors[1], 
                                    limits = c(0,1), 
                                    na.value = "grey50",
                                    name = "HSI")
    if (!is.null(points)){
      gg = gg + 
        ggplot2::geom_sf(data = points,
                         shape = "+",
                         color = "light blue")
    }
    gg = gg + ggplot2::facet_wrap(~month)
  } else {
    cols = c(absence = "black", presence = "orange", land = "grey50")           
    gg = ggplot2::ggplot() +
      stars::geom_stars(data = x[1]) + 
      ggplot2::scale_fill_manual(values = cols, 
                                 na.value = "grey50",
                                 name = "P/A") 
    if (!is.null(points)){
      gg = gg + 
        ggplot2::geom_sf(data = points,
                         shape = "+", 
                         color = "light blue")
    }
    gg = gg + ggplot2::facet_wrap(~month)
    ggplot2::facet_wrap(~month)
  }
  
  gg = gg + 
    ggplot2::labs(x = "Longitude", 
                  y = "Latitude",
                  title = title) + 
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, 
                                                       vjust = 1, 
                                                       hjust=1))
  
  if (!is.null(coast)) {
    gg = gg + 
      ggplot2::geom_sf(data = sf::st_geometry(coast), 
                       color = coast_color)
  } else {
    gg = gg + 
      ggplot2::coord_sf(crs = sf::st_crs(x))
  }
  gg
}


difference_prediction = function(cfg,
                                 what1 = "PRESENT-PRESENT-mon",
                                 what2 = "RCP85-2075-mon"){
  one = read_prediction(cfg, what1)
  two = read_prediction(cfg, what2)
  three = two - one
  
  gg = plot_prediction_difference(three,
    title = sprintf("%s %s: %s %s",
                    cfg$scientific_name, cfg$version, what1, what2) )
  
  filename = version_path(cfg, "images",
                          sprintf("difference_%s_%s.png", 
                                  what1, what2)) 
  ggsave(filename, plot = gg,
         width = 8, height = 8)
  
}

plot_prediction_difference = function(x, 
                                      colors = "Blue-Red",
                                      coast = read_coastline(),
                                      coast_color = "orange",
                                      title = "Prediction Difference Map",
                                      points = NULL){
  
  #' Plot a single stars attribute (variable) over many months
  #' 
  #' @param x stars object with one or more months along the 'month' dimension
  #' @param colors str the name of the color table to use.  See 
  #'  details here https://colorspace.r-forge.r-project.org/reference/scale_colour_continuous_diverging.html
  #'  This is ignored is the data type is not numeric.
  #' @param coast sf coast line or NULL to skip
  #' @param coast_color str, the color to use for the coast line
  #' @param title str the title to apply to the plot
  #' @return a ggplot2 object
  
  
  if (inherits(x[[1]][1], "numeric")){
    rng = range(x[[1]], na.rm = TRUE)
    rng = max(abs(rng)) * sign(rng)
    
    gg = ggplot2::ggplot() +
      stars::geom_stars(data = x[1]) + 
      colorspace::scale_fill_continuous_diverging(palette = colors,
                                                  limits = rng) +
      ggplot2::labs(fill = "Diff") +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, 
                                                         vjust = 1, 
                                                         hjust=1))
    
    if (!is.null(points)){
      gg = gg + 
        ggplot2::geom_sf(data = points,
                         shape = "+",
                         color = "light blue")
    }
    gg = gg + ggplot2::facet_wrap(~month)
  } else {
    cols = c(absence = "black", presence = "orange", land = "grey50")           
    gg = ggplot2::ggplot() +
      stars::geom_stars(data = x[1]) + 
      ggplot2::scale_fill_manual(values = cols, na.value = "grey50") 
    if (!is.null(points)){
      gg = gg + 
        ggplot2::geom_sf(data = points,
                         shape = "+", 
                         color = "light blue")
    }
    gg = gg + ggplot2::facet_wrap(~month)
    ggplot2::facet_wrap(~month)
  }
  
  gg = gg + 
    ggplot2::labs(x = "Longitude", y = "Latitude",
                  title = title) 
  
  if (!is.null(coast)) {
    gg = gg + 
      ggplot2::geom_sf(data = sf::st_geometry(coast), 
                       color = coast_color)
  } else {
    gg = gg + 
      ggplot2::coord_sf(crs = sf::st_crs(x))
  }
  gg
}
