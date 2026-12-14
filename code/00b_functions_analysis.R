# LOAD LIBRARIES ----
library(data.table)
library(rms)
library(survival)
library(survminer)
library(gridExtra)
library(pscl)
library(parallel)
library(boot)
library(ggplot2)
library(showtext)
library(plyr)

# REGRESSION ANALYSIS ----
custom.glm <- function(data, model_type, outcome, time_scale, offset, exposure,
                       exposure_transform, covariates, output_dir, return_output = FALSE){
  output_path <- file.path("outputs", "models", output_dir)
  if (!dir.exists(output_path)){
    dir.create(output_path, recursive = TRUE)
  }

  if (exposure_transform == "none") {
    exposure_term <- exposure
  } else if (exposure_transform == "z_score"){
    data[, paste0(exposure, "_z") := scale(get(exposure))]
    exposure_term <- paste0(exposure, "_z")
  } else if (exposure_transform == "rcs"){
    exposure_term <- paste0("rcs(", exposure, ", 3)")
  }
  
  if (model_type == "coxph") {
    predictors <- paste0(c(exposure_term, covariates), collapse = "+")
    surv_object <- paste0("Surv(", time_scale[1], ",", time_scale[2], ",", outcome, ")")
    cox_formula <- as.formula(paste0(c(surv_object, predictors), collapse = "~"))
    model <- cph(formula = cox_formula, data = data, x = TRUE, y = TRUE)  
    diag <- cox.zph(model)
    suppressWarnings(
      residuals_plot <- ggcoxzph(
        diag, 
        font.main = 8, 
        font.x = 8, 
        font.y = 8, 
        font.tickslab = 8
      )
    )
    ggsave(
      filename = file.path(output_path, "schoenfeld_residuals.pdf"),
      plot = arrangeGrob(grobs = residuals_plot), 
      width = 15,
      height = 7.5, 
      units = "in"
    )
    cat(
      "\n",
      "Nb of participants:",         data[, .N],                  "\n\n",
      "Nb of cases:",                data[get(outcome) == 1, .N], "\n\n",
      "Exposure:",                   exposure,                    "\n\n",
      "Covariates:",                 covariates,                  "\n\n",
      "Outcome:",                    outcome,                     "\n\n",
      "Survival object:",            surv_object,                 "\n\n",
      "Formula:",                    deparse(cox_formula),        "\n\n",
      file = file.path(output_path, "model_log.txt")
    )
  } else if (model_type == "zinb"){
    if(!is.null(offset)){
      offset_term <- paste0("offset(log(", offset, "))")
    } else {
      offset_term <- NULL
    }
    terms <- paste0(c(exposure_term, covariates, offset_term), collapse = "+")
    zinb_formula <- as.formula(paste0(outcome, "~", terms, "|", terms))
    model <- zeroinfl(formula = zinb_formula, data = data, dist = "negbin")
    
  }

  saveRDS(model, file.path(output_path, "model.RDS"))
  if (return_output){
    return(model)
  }
}

# COX PH MODEL ESTIMATES ----
estimates.cox <- function(data, model, exposure, output_dir){
  output_path <- file.path("outputs", "models", output_dir)
  suppressWarnings(dd <- datadist(data))
  options(datadist = dd)
  predict_args <- list(model, fun = exp, ref.zero = TRUE)
  predict_args[[exposure]] <- data[, get(exposure)]
  prediction <- do.call(Predict, predict_args)
  pred_df <- data.table(prediction)
  saveRDS(pred_df, file.path(output_path, "estimates.RDS"))
}

# ZI NEGATIVE BINOMIAL REGRESSION ESTIMATES ----
estimates.zinb <- function(data, model, exposure, output_dir, model_name){
  output_path <- file.path("outputs", "models", output_dir, model_name)
  if (grepl("rcs", paste(deparse(formula(model)), collapse = ""))) {
    pred_df <- data.table(matrix(data[, rcs(get(exposure), 3)], ncol = 2))
    setnames(pred_df, paste0(exposure, strrep("'", 0:(ncol(pred_df) - 1))))
  } else if (grepl("_z", paste(deparse(formula(model)), collapse = ""))){
    pred_df <- data.table(data[, scale(get(exposure))])
    setnames(pred_df, paste0(exposure, "_z"))
  } else {
    pred_df <- data.table(data[, get(exposure)])
    setnames(pred_df, exposure)
  }
  model_var <- all.vars(formula(model))
  covariates <- setdiff(model_var, c(model_var[1], exposure))
  for (var in covariates) {
    if (data[, is.numeric(get(var))]) {
      ref_value <- data[, mean(get(var))]
      pred_df[, (var) := ref_value]
    } else if (data[, is.factor(get(var))]) {
      ref_value <- data[, .N, by = var][which.max(N), get(var)]
      pred_df[, (var) := ref_value]
    }
  }
  f <- function(data, i){
    m <- zeroinfl(
      formula = model$formula,
      data = data[i, ],
      dist = "negbin",
      start = list(
        count = model$coefficients$count, 
        zero = model$coefficients$zero
      )
    )
    predict(m, pred_df)
  }
  set.seed(1)
  n_cores <- detectCores() - 1
  cluster_boot <- makePSOCKcluster(n_cores)
  yhat_boot <- boot(data, f, R = 1000, parallel = "snow")
  saveRDS(yhat_boot, file.path(output_path, "boostrap.RDS"))
  pred_df[, yhat := yhat_boot$t0]
  ci <- data.table(t(apply(yhat_boot$t, 2, quantile, probs = c(0.025, 0.975))))
  pred_df[, c("lower", "upper") := ci]
  saveRDS(pred_df, file.path(output_path, "estimates.RDS"))
}

# PLOT ESTIMATES ----
plot.estimates <- function(data, exposure, x_title, y_title, output_dir, file_name, 
                           return_plot = FALSE, ...){
  font_add(family = "arial", regular = "arial.ttf")
  showtext_opts(dpi = 600)
  showtext_auto()
  x_max <- data[, max(get(exposure))]
  y_min <- round_any(data[, min(lower)], 0.1, floor) - 0.1
  y_min <- if (y_min < 0) 0 else y_min
  y_max <-  data[, max(upper)]
  plot <- ggplot(data = data) +
    aes(
      x = get(exposure),
      xmin = 0,
      xmax = x_max,
      ymin = y_min,
      ymax = y_max
    ) +
    geom_ribbon(
      aes(ymin = lower, ymax = upper), 
      fill = "skyblue4",
      alpha = 0.33,
      linetype = "blank"
    ) +
    geom_line(
      aes(y = yhat),
      linewidth = 0.33,
      colour = "skyblue4") +
    geom_rug(
      aes(x = get(exposure)), 
      linewidth = 0.1, 
      colour = "skyblue4"
    ) +
    scale_x_continuous(
      name = paste0(x_title, (", min")),
      breaks = seq(0, x_max, by = 60),
      expand = c(0, 0)) +
    scale_y_continuous(
      name = y_title, 
      breaks = c(seq(0, 1, 0.1), seq(1, 100, 0.5)),
      labels = function(x) ifelse(x == 1, "1", x),
      expand = c(0, 0)
    ) +
    coord_transform(...) +
    theme_classic(base_family = "arial") +
    theme(
      axis.title = element_text(size = 8),
      axis.text = element_text(size = 7),
      axis.line = element_line(linewidth = 0.33),
      axis.ticks = element_line(linewidth = 0.33),
      plot.margin = unit(
        if (return_plot) c(0.675, 0.25, 0.25, 0.25) else c(0.25, 0.25, 0.25, 0.25),
        "cm"
      )
    )
  if (return_plot){
    return(plot)
  } else {
    output_path <- file.path("outputs", "plots", output_dir, file_name)
    ggsave(
      paste0(output_path,".pdf"), 
      width = 18,
      height = 12,
      units = "cm",
      create.dir = TRUE
    )
    ggsave(
      paste0(output_path,".png"), 
      width = 4200,
      height = 2800,
      units = "px",
      dpi = 600
    )
  }
}