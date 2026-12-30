extract_obsbkg_env = function(cfg,
                              x = read_obsbkg(cfg)){
  
  #' Select observations and background points, by thinning and weighted sampling.
  #' Points are save in "<scientificname>/<version>/obsbkg_<something>.gpkg" where
  #' <something> indicates the scenario, period and interval (of which we only deal
  #' with month)
  #' 
  #' @param cfg configuration list
  #' @param x data frame of obsbkg point locations
  #' @return the input configuration list invisibly

  path = data_path("brickman")
  opath = data_path(scientific_name(cfg$scientificname),
                    cfg$version,
                    "data") |>
    make_path()
  r = env_database(path) |>
    dplyr::filter(interval %in% c("mon")) |>
    dplyr::mutate(.name = paste(.data$scenario, .data$year, .data$interval, sep = "-"))
  static = env_database(path) |>
    dplyr::filter(scenario == "STATIC") |>
    read_env_vars(path)
  geomcol = attributes(x)$sf_column
  if (cfg$verbose) log_info("extracting environmental covariates")
  r = r |>
    dplyr::group_by(scenario, year, interval) |>
    dplyr::group_map(
      function(grp, key){
        ofile = file.path(opath, 
                          sprintf("obsbkg_%s.gpkg", grp$.name[1]))
        stat = stars::st_extract(static, x |> sf::st_coordinates())
        s = read_env_vars(grp, path)
        extract_env_by_month(s, x, form = "wide") |>
          dplyr::bind_cols(stat) |>
          dplyr::relocate(dplyr::all_of(geomcol), 
                          .after = dplyr::last_col()) |>
          dplyr::select(-dplyr::any_of(".id")) |>
          sf::write_sf(ofile)  
      }, .keep = TRUE)
  
  invisible(cfg)
}



select_obs_and_background = function(cfg,
                             obsbkg_function = cfg$point_selection$fun,
                             extra_name = NULL,
                             ...){
 
  #' Select observations and background points, by thinning and weighted sampling.
  #' Points are save in "<scientificname>/<version>/obsbkg.gpkg" unless the caller
  #' provides `extra_name` in which case the file is saved as 
  #' "<scientificname>/<version>/obsbkg_<extra_name>.gpkg". Also, a plot of monthly distributions is
  #' saved in "<scientificname>/<version>/images/obsbkg_month.png"
  #' 
  #' @param cfg configuration list
  #' @param obsbkg_function the name of the function to select obs and background points,
  #'   This is likely in the config, but you can override it here
  #' @param extra_name chr, in case you want to save this run with an extra added to the
  #'   output filename
  #' @param ... other arguments for `obsbkg_function`
  #' @return the input configuration list invisibly
  
  if (is.null(obsbkg_function)) obsbkg_function = 'basic_obs_and_background_selection'
  fun = get(obsbkg_function)
  
  if (cfg$verbose) log_info("selecting with %s()", obsbkg_function)
  obsbkg = fun(cfg, extra_name = extra_name, ...)
  if (cfg$verbose) log_info("mapping observations and background")
  gg = map_obsbkg(cfg, x = obsbkg, extra_name = extra_name, save_file = TRUE)
  gg = map_obsbkg(cfg, x = obsbkg, interval = "all", extra_name = extra_name, save_file = TRUE)
  
  
  invisible(cfg)
}

basic_obs_and_background_selection = function(cfg,
                                              extra_name = NULL,
                                              opath = data_path(scientific_name(cfg$scientificname), 
                                                                cfg$version, 
                                                                "data"),
                                              ...){
  #' A basic function for selecting observations and background by thinning and
  #' weighted sampling.  You can write your own if you have different needs or ideas.
  #' @param extra_name chr, in case you want to save this run with an extra added to the
  #'   output filename
  #' @param opath chr, the output path
  #' @param ... unused for now
  #' @return data frame (spatial) of observations and background points
  
  opath = make_path(opath)
  obs = read_observations(cfg)
  mask = read_mask()

  # this step ensures that an element is TRUE or FALSE, but if NULL then make it FALSE
  if (is.null(cfg$thinning$thin_by_cell))  cfg$thinning$thin_by_cell = FALSE
  if (cfg$thinning$thin_by_cell){
    obs = sapply(month.abb,
                         function(mon){ 
                           tidysdm::thin_by_cell(obs |> dplyr::filter(month == mon), mask)
                         }, simplify = FALSE) |>
      dplyr::bind_rows() 
  }
  if(is.null(cfg$thinning$thin_by_dist)) cfg$thinning$thin_by_dist = FALSE
  if (cfg$thinning$thin_by_dist){
    obs = sapply(month.abb,
                 function(mon){ 
                   tidysdm::thin_by_dist(obs |> dplyr::filter(month == mon), 
                                         dist_min = cfg$thinning$distance)
                 }, simplify = FALSE) |>
      dplyr::bind_rows() 
  }
  
  # make a plot
  if (cfg$thinning$thin_by_cell || cfg$thinning$thin_by_dist){
    map_observations(cfg, x = obs, interval = "month", extra_name = "thinned_obs")
  }
  
  #chose how many to select per month - standard for the year or by month?
  n_per_month = dplyr::count(sf::st_drop_geometry(obs), month)
  if (is.null(cfg$point_selection$n_per)) cfg$point_selection$n_per = "year"
  n_per = if(cfg$point_selection$n_per == "month"){
    n_per_month |> 
      dplyr::pull(n) |>
      rlang::set_names(n_per_month$month)
  } else {
    m = n_per_month |> 
      dplyr::pull(n) |>
      mean(na.rm = TRUE)
    rep(m, 12) |>
      rlang::set_names(n_per_month$month)
  }
  
  if (is.null(cfg$thinning$bias_map))  cfg$thinning$bias_map = FALSE
  if(cfg$thinning$bias_map){
    sample_map = rasterize_point_density(obs, mask)
    sample_method = "bias"
  } else {
    sample_map = mask
    sample_method = "random"
  }
  
  obsbkg = sapply(month.abb,
                  function(mon){ 
                    tidysdm::sample_background(obs |> filter(month == mon), # <- just this month
                                      sample_map,
                                      method = sample_method,  # <-- it needs to know it's a bias map
                                      return_pres = TRUE, # <-- give me the obs back, too
                                      n = n_per[[mon]]) |>   # <-- how many points
                      mutate(month = mon, .before = 1)
                  }, simplify = FALSE) |>
    bind_rows() |>
    mutate(month = factor(month, levels = month.abb)) |>
    sf::write_sf(file.path(opath, 
                           ifelse(is_nullna(extra_name),
                                  "obsbkg.gpkg",
                                  sprintf("obsbkg_%s.gpkg", extra_name[1]))))
  obsbkg
}


read_obsbkg_env = function(cfg, 
                           what = "PRESENT-PRESENT-mon",
                           transform = !is.null(cfg$covariates$transform_fun),
                           form = c("wide", "long")[1]){
  
  #' Read a data frame (spatial) of observation and background env data for a given
  #' scenario-year-interval combiantion
  #' 
  #' @param cfg configuration list
  #' @param what chr, the name of the scenario-year-interval combo
  #' @param transform logical, if TRUE transform variable (log, etc) as 
  #'   indicated by config
  #' @param form chr, either "wide" (default) or "long"
  #' @return data frame (spatial)
  
  file = data_path(scientific_name(cfg$scientificname), 
                   cfg$version, 
                   "data",
                   sprintf("obsbkg_%s.gpkg", what))
  
  x = sf::read_sf(file) |>
    dplyr::mutate(class = factor_class(.data$class),
                  month = month_as_number(.data$month))
  
  if (transform){
   fun = cfg$covariates$transform_fun
   if (!is.null(fun)){
     fun = get(fun)
     x = fun(x, cfg)
   }
  }
  
  
  if (tolower(form[1]) == "long"){
    geomcol = attributes(x)$sf_column
    x = tidyr::pivot_longer(x,
                            -dplyr::any_of(c("month", "class",geomcol)),
                            names_to = "var",
                            values_to = "value") |>
      dplyr::relocate(dplyr::all_of(geomcol), 
                      .after = dplyr::last_col())
  }
  x
}

basic_covariate_transform = function(x, cfg){
  
  log_plus = function(x, plus = 0.01) log10(x + plus)
  
  #' Transform data according specs found in the default config
  #' 
  #' @param x data frame of environmental data
  #' @param cfg configuration list
  if (length(cfg$covariates$log_me) > 0){
    x = x |>
      dplyr::mutate(dplyr::across(cfg$covariates$log_me,
                                  ~ log10(.x + 0.01),
                                  .unpack = TRUE))
  }
  #if ("month" %in% names(x) && !is.numeric(x$month)){
  #  x = x |>
  #    dplyr::mutate(month = month_as_number(.data$month))
  #}
  
  return(x)
}

read_obsbkg = function(cfg, extra_name = NULL){
  
  #' Read a data frame (spatial) of observation and background points
  #' 
  #' @param cfg configuration list
  #' @param extra_name chr, and optional extra name added to the file that you want
  #'   to read.  See [select_obs_and_background]
  #' @return data frame (spatial)
  file = data_path(scientific_name(cfg$scientificname), 
                   cfg$version, 
                   "data",
                   ifelse(is_nullna(extra_name),
                          "obsbkg.gpkg",
                          sprintf("obsbkg_%s.gpkg", extra_name[1])))
  x = sf::read_sf(file)
  if("class" %in% names(x)) x = dplyr::mutate(x, class = factor_class(.data$class))
  if("month" %in% names(x)) x = dplyr::mutate(x, month = month_as_number(.data$month))
  x
}

map_obsbkg = function(cfg,
                       x = read_obsbkg(cfg),
                       save_file = TRUE,
                       extra_name = NULL,
                       interval = c("month", "all")[1],
                       theme = ifelse(interval == "month", ggplot2::theme_bw, ggplot2::theme_gray)){
  #' Map observations and background by month or all
  #' 
  #' @param cfg configuration list
  #' @param x data frame of the data to map
  #' @param interval chr, one of "month" (default) or "all"
  #' @param save_file logical, if TRUE then save the file disk in 
  #'    <species>/<version>/map_<interval>.png
  #' @param extra_name NA (or NULL) of character, something to add to the filename, by default
  #'   nothing is added, but use this to add, say, "thinned" or whatever
  #' @param theme NULL or a ggplot2 theme
  #' @return, ggplot2 object
  #' 
  coast = read_coastline()
  gg = ggplot2::ggplot() +
    ggplot2::geom_sf(data = x, 
            mapping = ggplot2::aes(col = class),
            alpha =  0.4, shape = "circle small", size = 1) +
    ggokabeito::scale_fill_okabe_ito() +  # <-- colorblind friendly for N Record
    ggplot2::geom_sf(data = coast, col = "orange")  + 
    ggplot2::labs(x = NULL, y = NULL, 
                  title = sprintf("%s %s", cfg$scientificname, cfg$version)) + 
    
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle=90, vjust=.5, hjust=1)) 
  
  if (!is.null(theme)) gg = gg + theme()
  
  if (interval[1] == "month"){
    gg = gg + ggplot2::facet_wrap(~month)
  }
  
  if(save_file){
    path =  data_path(scientific_name(cfg$scientificname), cfg$version, "images") |>
      make_path()
    ofile = file.path(path, sprintf("map_obsbkg_%s.png", interval[1]))
    if (!is.null(extra_name) && !is.na(extra_name)) {
      ofile = sub(".png", paste0("_", extra_name, ".png"))
    }
    ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  }
  gg
}

histogram_obsbkg_env = function(cfg,
                            x = read_obsbkg_env(cfg, form = "long"), 
                            save_file = TRUE,
                            extra_name = NULL){
  
  #' Plot obsbkg histograms of env data parsed by obs/bkg
  #' 
  #' @param cfg configuration list
  #' @param x data frame of observations
  #' @param save_file logical, if TRUE then save the file disk in 
  #'   <species>/<version>/histogram_obsbkg_<interval>.png
  #' @param extra_name NA (or NULL) of character, something to add to the filename, by default
  #'   nothing is added, but use this to add, say, "thinned"
  #' @return, ggplot2 object
  
  
  # we don't need the spatial info
  x = sf::st_drop_geometry(x) |>
    dplyr::filter(.data$var != "mask")
 
  gg = ggplot2::ggplot(data = x,
                       mapping = ggplot2::aes(x = value))  + 
    ggplot2::geom_histogram(mapping = ggplot2::aes(fill = class,
                                                   color = class),
                            alpha = 0.5, 
                            position = "identity") +
    ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version)) +
    ggplot2::facet_wrap(~var,
                        scales = "free")
    
  
  if (save_file){
    path =  data_path(scientific_name(cfg$scientificname), cfg$version, "images") |>
      make_path()
    ofile = file.path(path, ifelse(is_nullna(extra_name[1]), 
                                   "histogram_obsbkg_env.png",
                                   sprintf("histogram_obsbkg_env_%s.png", extra_name[1])))
    ggplot2::ggsave(ofile, plot = gg, width = 8, height = 6)
  }
  gg
}

