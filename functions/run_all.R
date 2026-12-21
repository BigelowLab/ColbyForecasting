run_all = function(cfg){
  #' Run all of the post-fetching steps
  #' 
  #' @param cfg configuration list
  #' @return the input list (invisibly)
  
  if (cfg$verbose) log_info("run_all %s %s", cfg$scientificname, cfg$version)
  
  cfg |>
    select_obs_and_background() |>  
    extract_obsbkg_env() |>
    split_model_data() |>
    build_workflow() |>
    build_prediction() 
    
  
  invisible(cfg)
}


run_all_multiple = function(cfgs){
  #' Run all of the post-fetching steps for multiple versions
  #' 
  #' @param cfg one or more configuration list
  #' @return the inout list (invisibly)
  lapply(cfgs,
         function(cfg){
           if (cfg$verbose) log_info("running version %s %s", cfg$scientificname, cfg$version)
            run_all(cfg)
         })
}