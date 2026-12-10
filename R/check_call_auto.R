# Automatically generated module API check functions. Think twice before editing them manually.
({
# styler: off

# dv.swimmerplot::mod_swimmerplot
check_mod_swimmerplot_auto <- function(afmm, datasets, module_id, subject_level_dataset_name, exposure_dataset_name,
    response_dataset_name, subjid_var, group_by_vars, sort_by_vars, sort_direction, trt_start_day_var,
    trt_end_day_var, trt_ongoing_var, trt_tooltip_vars, trt_group_var, trt_legend_label, color_palette,
    result_study_day_var, result_tooltip_vars, trt_annotation_vars, trt_annotation_x, result_cat_var,
    result_legend_label, shape_mapping, plot_title, plot_subtitle, plot_x_label, plot_y_label, plot_width,
    plot_height, receiver_id, filter_data, filter_var, filter_values, filter_default_vals, err) {
    OK <- logical(0)
    used_dataset_names <- new.env(parent = emptyenv())
    OK[["module_id"]] <- CM$check_module_id("module_id", module_id, err)
    flags <- list(subject_level_dataset_name = TRUE)
    OK[["subject_level_dataset_name"]] <- CM$check_dataset_name("subject_level_dataset_name", subject_level_dataset_name,
        flags, datasets, used_dataset_names, err)
    flags <- structure(list(), names = character(0))
    OK[["exposure_dataset_name"]] <- CM$check_dataset_name("exposure_dataset_name", exposure_dataset_name,
        flags, datasets, used_dataset_names, err)
    "NOTE: response_dataset_name (dataset_name) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    subkind <- list(kind = "or", options = list(list(kind = "character"), list(kind = "factor")))
    flags <- list(subjid_var = TRUE)
    OK[["subjid_var"]] <- OK[["subject_level_dataset_name"]] && CM$check_dataset_colum_name("subjid_var",
        subjid_var, subkind, flags, subject_level_dataset_name, datasets[[subject_level_dataset_name]],
        err)
    subkind <- list(kind = "anything")
    flags <- list(one_or_more = TRUE, optional = TRUE)
    OK[["group_by_vars"]] <- OK[["subject_level_dataset_name"]] && CM$check_dataset_colum_name("group_by_vars",
        group_by_vars, subkind, flags, subject_level_dataset_name, datasets[[subject_level_dataset_name]],
        err)
    subkind <- list(kind = "anything")
    flags <- list(one_or_more = TRUE, optional = TRUE)
    OK[["sort_by_vars"]] <- OK[["subject_level_dataset_name"]] && CM$check_dataset_colum_name("sort_by_vars",
        sort_by_vars, subkind, flags, subject_level_dataset_name, datasets[[subject_level_dataset_name]],
        err)
    "NOTE: sort_direction (character) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    subkind <- list(kind = "numeric", min = NA, max = NA)
    flags <- structure(list(), names = character(0))
    OK[["trt_start_day_var"]] <- OK[["exposure_dataset_name"]] && CM$check_dataset_colum_name("trt_start_day_var",
        trt_start_day_var, subkind, flags, exposure_dataset_name, datasets[[exposure_dataset_name]],
        err)
    subkind <- list(kind = "numeric", min = NA, max = NA)
    flags <- structure(list(), names = character(0))
    OK[["trt_end_day_var"]] <- OK[["exposure_dataset_name"]] && CM$check_dataset_colum_name("trt_end_day_var",
        trt_end_day_var, subkind, flags, exposure_dataset_name, datasets[[exposure_dataset_name]], err)
    subkind <- list(kind = "logical")
    flags <- list(optional = TRUE)
    OK[["trt_ongoing_var"]] <- OK[["exposure_dataset_name"]] && CM$check_dataset_colum_name("trt_ongoing_var",
        trt_ongoing_var, subkind, flags, exposure_dataset_name, datasets[[exposure_dataset_name]], err)
    subkind <- list(kind = "anything")
    flags <- list(one_or_more = TRUE, optional = TRUE)
    OK[["trt_tooltip_vars"]] <- OK[["exposure_dataset_name"]] && CM$check_dataset_colum_name("trt_tooltip_vars",
        trt_tooltip_vars, subkind, flags, exposure_dataset_name, datasets[[exposure_dataset_name]], err)
    subkind <- list(kind = "anything")
    flags <- structure(list(), names = character(0))
    OK[["trt_group_var"]] <- OK[["exposure_dataset_name"]] && CM$check_dataset_colum_name("trt_group_var",
        trt_group_var, subkind, flags, exposure_dataset_name, datasets[[exposure_dataset_name]], err)
    flags <- list(optional = TRUE)
    OK[["trt_legend_label"]] <- CM$check_type("trt_legend_label", trt_legend_label, "character", flags,
        err)
    flags <- list(zero_or_more = TRUE, optional = TRUE)
    OK[["color_palette"]] <- CM$check_type("color_palette", color_palette, "character", flags, err)
    "NOTE: result_study_day_var (col) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    "NOTE: result_tooltip_vars (col) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    subkind <- list(kind = "anything")
    flags <- list(one_or_more = TRUE, optional = TRUE)
    OK[["trt_annotation_vars"]] <- OK[["exposure_dataset_name"]] && CM$check_dataset_colum_name("trt_annotation_vars",
        trt_annotation_vars, subkind, flags, exposure_dataset_name, datasets[[exposure_dataset_name]],
        err)
    "NOTE: trt_annotation_x (numeric) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    "NOTE: result_cat_var (col) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    flags <- list(optional = TRUE)
    OK[["result_legend_label"]] <- CM$check_type("result_legend_label", result_legend_label, "character",
        flags, err)
    "NOTE: shape_mapping (numeric) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    flags <- list(optional = TRUE)
    OK[["plot_title"]] <- CM$check_type("plot_title", plot_title, "character", flags, err)
    flags <- list(optional = TRUE)
    OK[["plot_subtitle"]] <- CM$check_type("plot_subtitle", plot_subtitle, "character", flags, err)
    flags <- list(optional = TRUE)
    OK[["plot_x_label"]] <- CM$check_type("plot_x_label", plot_x_label, "character", flags, err)
    flags <- list(optional = TRUE)
    OK[["plot_y_label"]] <- CM$check_type("plot_y_label", plot_y_label, "character", flags, err)
    "NOTE: plot_width (numeric) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    "NOTE: plot_height (numeric) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    flags <- list(optional = TRUE)
    OK[["receiver_id"]] <- CM$check_type("receiver_id", receiver_id, "character", flags, err)
    "NOTE: filter_data (dataset_name) tagged as \"manual_check\""
    "      The expectation is that it either does not require automated checks or that"
    "      the caller of this function has written manual checks near the call site."
    flags <- list(optional = TRUE)
    OK[["filter_var"]] <- CM$check_type("filter_var", filter_var, "character", flags, err)
    flags <- list(one_or_more = TRUE, optional = TRUE)
    OK[["filter_values"]] <- CM$check_type("filter_values", filter_values, "character", flags, err)
    flags <- list(one_or_more = TRUE, optional = TRUE)
    OK[["filter_default_vals"]] <- CM$check_type("filter_default_vals", filter_default_vals, "character",
        flags, err)
    for (ds_name in names(used_dataset_names)) {
        OK[["subjid_var"]] <- OK[["subjid_var"]] && CM$check_subjid_col(datasets, ds_name, get(ds_name),
            "subjid_var", subjid_var, err)
    }
    return(OK)
}

})
# styler: on
