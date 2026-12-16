build_workflow = function(cfg){
  #' Build a workflow of one or more models
  #' 
  #' @param cfg configuration list
  #' @return the input configuration list
  if (cfg$verbose) log_info("creating workflow_set")
  wflow = create_workflowset(cfg)
  if (cfg$verbose) log_info("creating metric_set")
  metrics = create_metric_set(cfg)
  if (cfg$verbose) log_info("reading training data")
  cv_tr_data = read_cv_training_data(cfg)
  if (cfg$verbose) log_info("training and tuning models - often a slow step")
  wflowset <- wflow |>
    workflow_map("tune_grid",
                resamples = cv_tr_data, 
                grid = cfg$tune_grid$grid,
                metrics = metrics, 
                verbose = cfg$tune_grid$verbose) 
  if (cfg$verbose) log_info("plotting metrics")
  gg = autoplot(wflowset) + 
    ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version))
  path = data_path(scientific_name(cfg$scientificname), cfg$version, "images") |>
    make_path()
  ofile = file.path(path, "plot_wflow_metrics.png")
  ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)

  if (cfg$verbose) log_info("selecting best model parameters based upon metrics")
 
  data = read_initial_split(cfg)

  model_fits = workflowset_selectomatic(wflowset, 
                                        data,
                                        metrics = metrics,
                                        filename = NULL) |>
    write_workflow(cfg)
  
  if (cfg$verbose) log_info("saving best-fit hyperparmeters")
  hyp = extract_hyperparameters(model_fits) |>
    write_hyperparameters(cfg)
  
  if (cfg$verbose) log_info("saving table of best metrics")
  metrics = model_fit_metrics(model_fits) |>
    readr::write_csv(version_path(cfg,
                                  "data",
                                  "model_fit_metrics.csv"))
  if (cfg$verbose) log_info("saving confusion matrix image")
  gg = model_fit_confmat(model_fits) +
    ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version))
  ofile = version_path(cfg, "images", "plot_confusion_matrix.png")
  ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  
  if (cfg$verbose) log_info("saving ROC_AUC image")
  gg = model_fit_roc_auc(model_fits) +
    ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version))
  ofile = version_path(cfg, "images", "plot_roc_auc.png")
  ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  
  if (cfg$verbose) log_info("saving VAR_IMP image")
  gg = model_fit_varimp_plot(model_fits) +
    ggplot2::labs(title = sprintf("%s %s", cfg$scientificname, cfg$version))
  ofile = version_path(cfg, "images", "plot_var_imp.png")
  ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
  
  if (cfg$verbose) log_info("saving partial dependence images (one for each model)")
  Names = c("default_glm" = "GLM", 
            "default_rf" = "Random Forest", 
            "default_btree" = "Boosted Tree", 
            "default_maxent" = "MaxEnt" )
  model_fits = model_fits |>
    dplyr::rowwise() |>
    dplyr::group_walk(
      function(row, key){
        if (cfg$verbose) log_info("making PDP for %s model", row$wflow_id)
        gg = try(model_fit_pdp(row, cfg,
                               title = sprintf("%s %s %s",
                                               cfg$scientificname,
                                               cfg$version,
                                               row$wflow_id)))
        
        # https://stackoverflow.com/questions/79907111/error-with-xgboost-predicting-on-new-data-when-there-is-no-target-column
        if (!inherits(gg, "try-error")){
          ofile = version_path(cfg, 
                               "images", 
                               sprintf("plot_var_imp_%s_%s_%s.png",
                                       scientific_name(cfg$scientificname),
                                       cfg$version,
                                       row$wflow_id))
          ggplot2::ggsave(ofile, plot = gg, width = 8, height = 8)
        }
      } )
      
  invisible(cfg)
}


create_metric_set = function(cfg){
  
  #' Creates [yardstick::metric_set()] from a configuration list of 
  #' metrics from **loaded** packages
  #' 
  #' @param cfg configuration list
  #' @return a yardstick::metric_set object
  
  nm = cfg$metrics
  m = switch(length(nm),
         yardstick::metric_set(get(nm[1])),
         yardstick::metric_set(get(nm[1]), get(nm[2])),
         yardstick::metric_set(get(nm[1]), get(nm[2]), get(nm[3])),
         yardstick::metric_set(get(nm[1]), get(nm[2]), get(nm[3]), get(nm[4])))
  a = attr(m, "metrics") |>
    rlang::set_names(nm)
  attr(m, "metrics") <- a
  m
}

create_workflowset = function(cfg){
  #' Creates a workflow with models, engines and metrics specified 
  #' in a configuration list
  #' 
  #' @param cfg configuration list
  #' @return a workflowsets:workflow_set object
  
  x = read_initial_split(cfg)
  train_x = rsample::training(x) |>
    #sf::st_drop_geometry() |>
    dplyr::select(dplyr::any_of(c("class", 
                                  cfg$covariates$names)))
  rec = recipes::recipe(dplyr::slice(train_x, 1), 
                        formula = class ~ .) 
  
  get_fun = function(what){
    # Given a name, retrieve a function from a package
    switch(what,
           "glm" = getFromNamespace("logistic_reg", "parsnip") ,
           "rf" = getFromNamespace("rand_forest", "parsnip") ,
           "btree" = getFromNamespace("boost_tree", "parsnip") ,
           "xgboost" = getFromNamespace("boost_tree", "parsnip"),
           "lightgbm" = getFromNamespace("boost_tree", "parsnip"),
           "maxnet" = getFromNamespace("maxent", "tidysdm"),
           "maxent" = getFromNamespace("maxent", "tidysdm"))
  }

  
  
  add_args = function(model, arglist,
                      nonargs = c("engine", "fun", "mode"),
                      funname = "tune",
                      fun = tune()){
    # A wrapper around set_args that transfers one of three values from a configuration list
    # to the argument list for creating a model ala parsnip::set_args()
    #
    # Arguments can be NULL, a scalar value or a function name like "tune" or "tune()" 
    # @param model the model (such as rand_forest())
    # @param arglist the list of arguments trimmed from a config list
    # @param nonargs chr, the names of any elements in `arglist` the should be ignored
    # @param funname chr, the name of the placeholder in arglist that need to be replaced 
    #  by `fun`
    # @param fun the function to apply when an argument value is "tune" or "tune()"
    # @return the input model with augmented argument list
    args = arglist[!(names(arglist) %in% nonargs) & !sapply(arglist, is.null)]
    args = sapply(args,
                  function(arg) {
                    if (inherits(arg, "character") && grepl(funname, arg, fixed = TRUE)){
                      arg <- fun
                    }
                    arg
                  }, simplify = FALSE)
    if (length(args) > 0){
      model = do.call(parsnip::set_args,  c(list(object = model), args))
    }
    model
  }
 
  nonargs = c("engine", "fun", "mode")
  
  models = sapply(names(cfg$model),
    function(nm){
      m = cfg$model[[nm]]
      fun = get_fun(nm)
      model= fun(mode = m$mode) |>
        parsnip::set_engine(m$engine) |>
        add_args(cfg$model[[nm]]) 
      
      #m = cfg$model[[nm]]
      #args = m[!(names(m) %in% nonargs) & !sapply(m, is.null)]
      #args = sapply(args,
      #              function(arg) {
      #                if (inherits(arg, "character") && grepl("tune", arg, fixed = TRUE)){
      #                  arg <- tune()
      #                }
      #                arg
      #              }, simplify = FALSE)
      #if (length(args) > 0) {
      #  model = do.call(parsnip::set_args,  c(list(object = model), args))
      #}
      model
    }, simplify = FALSE)
  
  
  
  
  rename_info = function(infos){
    lapply(seq_along(infos),
           function(i){
             infos[[i]]$model = names(models)[i]
             infos[[i]]
           })
  }
  wflow = workflowsets::workflow_set(
    preproc = list(default = rec),
    models = models) |>
    dplyr::mutate(wflow_id = names(models),
                  info = rename_info(.data$info))
  
  wflow
}

read_model_fit_metrics = function(cfg){
  #' Read model fit metrics table
  #' 
  #' @param cfg configuration list
  #' @return data fram of metrics (one model per row)
 filename = version_path(cfg,
                         "data",
                         "model_fit_metrics.csv") 
 readr::read_csv(filename, show_col_types = FALSE)
}


read_workflow = function(cfg){
  #' Read a workflow given the version and path
  #' 
  #' @param cfg configuration list
  #' @return workflow
  
  unbundle_workflows = function(x){
    lapply(x, bundle::unbundle)
  }
  
  filename = data_path(scientific_name(cfg$scientificname), 
                       cfg$version, 
                       "data",
                       "workflow.Rds")
  if (!file.exists(filename)) stop("file not found:", filename)
  readRDS(filename) |>
    dplyr::mutate(.workflow = unbundle_workflows(.data$.workflow))
}


write_workflow = function(x, cfg){
  
  #' Write a workflow given the workflow, version and path
  #' 
  #' @param x workflow object
  #' @param cfg configuration list
  #' @return workflow itself is returned (invisibly)

  bundle_workflows = function(x){
    lapply(x, bundle::bundle)
  }
  
  filename = data_path(scientific_name(cfg$scientificname), 
                       cfg$version, 
                       "data",
                       "workflow.Rds")
  x |>
    dplyr::mutate(.workflow = bundle_workflows(.data$.workflow)) |>
    saveRDS(filename) 
  invisible(x)
}


get_model_type = function(x){
  
  #' A convenience to quickly get the type name of a model 
  #' 
  #' @param x workflow object
  #' @return string value of the model type
  
  workflows::extract_spec_parsnip(x) |> 
    class() |>
    getElement(1)
}

get_workflow_engine = function(x){
  #' Given a workflow, extract the engine used
  #' 
  #' @param x a workflow object
  #' @return character workflow name
  workflows::extract_spec_parsnip(x)$engine
}


extract_hyperparameters = function(x){
  #' Given a table with one or more workflows, extract the 
  #' best hyperparameters and return in a named list suitable for saving to 
  #' yaml format
  #' 
  #' @param x data frame of workflowsets
  #' @return named list (one element per row of x) of hyperparameters
  
  x |>
    dplyr::rowwise() |>
    dplyr::group_map(
      function(row, key){
        args = workflows::extract_spec_parsnip(row$.workflow[[1]])$args #$fit$fit$spec$args
        sapply(names(args),
           function(nm){
             r = rlang::eval_tidy(args[[nm]]) 
             if (!is.null(r)) r = as.list(r)
             r
           })
      }) |>
  rlang::set_names(x$wflow_id)
}

write_hyperparameters = function(x, cfg){
  #' Write a best hyperparameters file
  #' @param x list of best hyperparameters for one or more workflow models
  #' @param cfg configuration list
  #' @return the input list of hyperparameters
  filename = data_path(scientific_name(cfg$scientificname), 
                       cfg$version, 
                       "data",
                       "best_hyperparameters.yaml")
  yaml::write_yaml(x, filename)
  x
}
 
read_hyperparameters = function(cfg){
  #' Read a best hyperparameters file
  #' @param cfg configuration list
  #' @return a list of best hyperparameter values
  filename = data_path(scientific_name(cfg$scientificname), 
                       cfg$version, 
                       "data",
                       "best_hyperparameters.yaml")
  yaml::read_yaml(filename)
} 



