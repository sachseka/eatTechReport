# Final item statistics and scale transformations. These
# inputs do not determine item selection or infer competence levels from PVs.
validate_main_test_stats <- function(data, config, main_test) {
  validate_main_test_data(main_test, config)
  fail <- function(message) stop(message, call. = FALSE)
  fields <- c("item_statistics", "transformations", "definitions")
  if (!is.list(data) || is.data.frame(data) || is.null(names(data)) ||
      anyDuplicated(names(data)) || !setequal(names(data), fields)) {
    fail("data$main_test_stats erwartet genau: item_statistics, transformations, definitions.")
  }
  transform_names <- names(data$transformations)
  transform_fields <- c("scale_id", "target", "source_label")
  reference_fields <- c(transform_fields, "m_ref", "sd_ref",
                        intersect("response_probability", transform_names))
  coefficient_fields <- c(transform_fields, "intercept", "slope")
  reference_input <- setequal(transform_names, reference_fields)
  if (!reference_input && !setequal(transform_names, coefficient_fields)) {
    fail(paste0("main_test_stats$transformations braucht scale_id, target und source_label ",
                "sowie entweder m_ref und sd_ref (optional response_probability) ",
                "oder intercept und slope."))
  }
  table_fields <- list(
    item_statistics = c("item_id", "p_correct", "logit"),
    transformations = if (reference_input) reference_fields else coefficient_fields
  )
  for (name in names(table_fields)) {
    table <- data[[name]]
    if (!is.data.frame(table) || !nrow(table) || anyDuplicated(names(table)) ||
        !setequal(names(table), table_fields[[name]])) {
      fail(paste0("main_test_stats$", name, " muss eine nichtleere Tabelle mit genau ",
                  paste(table_fields[[name]], collapse = ", "), " sein."))
    }
    if (any(vapply(table, function(column) {
      !is.atomic(column) || !is.null(dim(column)) || length(column) != nrow(table)
    }, logical(1)))) {
      fail(paste0("main_test_stats$", name, " braucht eindimensionale Spalten mit einem Wert je Zeile."))
    }
  }
  strings <- function(value, label, unique = FALSE) {
    if (!is.character(value) || anyNA(value) || any(!nzchar(trimws(value))) ||
        any(grepl("[[:cntrl:]]", value)) || (unique && anyDuplicated(value))) {
      fail(paste0(label, " braucht nichtleere Zeichenketten ohne Fehlwerte",
                  if (unique) " und ohne Duplikate" else "", "."))
    }
  }
  numbers <- function(value, label) {
    if (!is.numeric(value) || is.complex(value) || any(!is.finite(value))) {
      fail(paste0(label, " braucht endliche reelle Zahlen."))
    }
  }
  definitions <- data$definitions
  definition_fields <- c("p_correct", "logit", "population")
  if (!is.list(definitions) || is.data.frame(definitions) || is.null(names(definitions)) ||
      anyDuplicated(names(definitions)) || !setequal(names(definitions), definition_fields)) {
    fail("main_test_stats$definitions erwartet genau: p_correct, logit, population.")
  }
  for (name in definition_fields) {
    value <- definitions[[name]]
    if (length(value) != 1L || !is.null(dim(value))) {
      fail(paste0("main_test_stats$definitions$", name, " braucht genau einen Beschreibungstext."))
    }
    strings(value, paste0("main_test_stats$definitions$", name))
  }
  items <- main_test_items(main_test)
  item_stats <- data$item_statistics
  strings(item_stats$item_id, "main_test_stats$item_statistics$item_id", unique = TRUE)
  if (any(!item_stats$item_id %in% items$item_id)) {
    fail("main_test_stats$item_statistics$item_id enthaelt unbekannte IDs.")
  }
  if (!setequal(item_stats$item_id, items$item_id)) {
    fail("main_test_stats$item_statistics muss jedes ausgewaehlte Item genau einmal enthalten.")
  }
  numbers(item_stats$p_correct, "main_test_stats$item_statistics$p_correct")
  if (any(item_stats$p_correct < 0 | item_stats$p_correct > 1)) {
    fail("main_test_stats$item_statistics$p_correct muss zwischen 0 und 1 liegen.")
  }
  numbers(item_stats$logit, "main_test_stats$item_statistics$logit")
  transforms <- data$transformations
  strings(transforms$scale_id, "main_test_stats$transformations$scale_id")
  strings(transforms$target, "main_test_stats$transformations$target")
  strings(transforms$source_label, "main_test_stats$transformations$source_label")
  item_scales <- config$domains$scale_id[match(items$domain_id, config$domains$domain_id)]
  scale_ids <- unique(config$domains$scale_id[config$domains$scale_id %in% item_scales])
  if (any(!transforms$scale_id %in% scale_ids)) {
    fail("main_test_stats$transformations enthaelt unbekannte oder ungenutzte Skalen.")
  }
  if (any(!transforms$target %in% c("person", "item"))) {
    fail("main_test_stats$transformations$target erlaubt nur person und item.")
  }
  keys <- paste(transforms$scale_id, transforms$target, sep = "\r")
  if (anyDuplicated(keys)) fail("main_test_stats$transformations enthaelt doppelte Skala-Ziel-Zuordnungen.")
  expected <- unlist(lapply(scale_ids, function(id) paste(id, c("person", "item"), sep = "\r")),
                     use.names = FALSE)
  if (!setequal(keys, expected)) {
    fail("main_test_stats$transformations braucht person und item fuer jede verwendete Skala.")
  }
  if (reference_input) {
    numbers(transforms$m_ref, "main_test_stats$transformations$m_ref")
    numbers(transforms$sd_ref, "main_test_stats$transformations$sd_ref")
    if (any(transforms$sd_ref <= 0)) fail("main_test_stats$transformations$sd_ref muss positiv sein.")
    probability <- transforms[["response_probability"]]
    if (!is.null(probability)) {
      supplied <- !is.na(probability)
      valid_type <- (is.numeric(probability) && !is.complex(probability)) ||
        (is.logical(probability) && !any(supplied))
      if (!valid_type || any(is.nan(probability)) ||
          any(probability[supplied] <= 0 | probability[supplied] >= 1)) {
        fail("main_test_stats$transformations$response_probability braucht Werte groesser 0 und kleiner 1 oder NA.")
      }
      if (any(supplied & transforms$target != "item")) {
        fail("main_test_stats$transformations$response_probability darf nur fuer target = 'item' angegeben werden.")
      }
    }
    transforms <- main_test_transformation_coefficients(transforms)
    if (any(!is.finite(transforms$intercept) | !is.finite(transforms$slope))) {
      fail("m_ref und sd_ref erzeugen nichtendliche Transformationskoeffizienten.")
    }
  }
  numbers(transforms$intercept, "main_test_stats$transformations$intercept")
  numbers(transforms$slope, "main_test_stats$transformations$slope")
  if (any(transforms$slope <= 0)) fail("main_test_stats$transformations$slope muss positiv sein.")
  item_transform <- match(paste(item_scales, "item", sep = "\r"), keys)
  logits <- item_stats$logit[match(items$item_id, item_stats$item_id)]
  scores <- transforms$intercept[item_transform] + transforms$slope[item_transform] * logits
  if (any(!is.finite(scores))) fail("Die gelieferte Itemtransformation erzeugt nichtendliche Berichtswerte.")
  invisible(TRUE)
}

main_test_transformation_coefficients <- function(transforms) {
  transforms <- as.data.frame(transforms)
  if ("m_ref" %in% names(transforms)) {
    transforms$slope <- 100 / transforms$sd_ref
    transforms$intercept <- 500 - transforms$slope * transforms$m_ref
    probability <- transforms[["response_probability"]]
    shifted <- which(!is.na(probability))
    if (length(shifted)) {
      transforms$intercept[shifted] <- transforms$intercept[shifted] +
        transforms$slope[shifted] * stats::qlogis(probability[shifted])
    }
  }
  transforms[c("scale_id", "target", "intercept", "slope", "source_label")]
}

summarise_main_test_stats <- function(data, config, main_test) {
  validate_main_test_stats(data, config, main_test)
  items <- main_test_items(main_test)
  items <- items[order(match(items$domain_id, config$domains$domain_id), items$task_id,
                       items$item_id, method = "radix"), , drop = FALSE]
  items$scale_id <- config$domains$scale_id[match(items$domain_id, config$domains$domain_id)]
  stats_index <- match(items$item_id, data$item_statistics$item_id)
  items$p_correct <- data$item_statistics$p_correct[stats_index]
  items$logit <- data$item_statistics$logit[stats_index]
  scale_ids <- unique(config$domains$scale_id[config$domains$scale_id %in% items$scale_id])
  transforms <- main_test_transformation_coefficients(data$transformations)
  transforms <- transforms[order(match(transforms$scale_id, scale_ids),
                                 match(transforms$target, c("person", "item"))), , drop = FALSE]
  item_transforms <- transforms[transforms$target == "item", , drop = FALSE]
  index <- match(items$scale_id, item_transforms$scale_id)
  items$report_score <- item_transforms$intercept[index] + item_transforms$slope[index] * items$logit
  modules <- main_test_modules(main_test)
  module_items <- main_test_module_items(main_test)
  rows <- list()
  for (i in seq_len(nrow(modules))) {
    ids <- module_items$item_id[module_items$module_id == modules$module_id[i]]
    selected <- items[items$item_id %in% ids, , drop = FALSE]
    for (scale_id in scale_ids) {
      values <- selected[selected$scale_id == scale_id, , drop = FALSE]
      if (!nrow(values)) next
      rows[[length(rows) + 1L]] <- data.frame(
        module_id = modules$module_id[i], label = modules$label[i], scale_id = scale_id,
        n_items = nrow(values), mean_p_correct = mean(values$p_correct),
        mean_logit = mean(values$logit), min_report_score = min(values$report_score),
        max_report_score = max(values$report_score), stringsAsFactors = FALSE)
    }
  }
  result <- list(item_statistics = items, module_statistics = do.call(rbind, rows),
                 transformations = transforms,
                 definitions = data$definitions[c("p_correct", "logit", "population")])
  for (name in c("item_statistics", "module_statistics", "transformations")) {
    rownames(result[[name]]) <- NULL
  }
  result
}

example_main_test_stats <- function(config, main_test) {
  validate_main_test_data(main_test, config)
  items <- main_test_items(main_test)
  items <- items[order(items$item_id, method = "radix"), , drop = FALSE]
  n <- nrow(items)
  # Deliberately illustrative statistics, independent of person PVs and cuts.
  logits <- seq(-1.4, 1.6, length.out = n)
  stats <- data.frame(item_id = items$item_id, p_correct = seq(0.82, 0.24, length.out = n),
                       logit = logits, stringsAsFactors = FALSE)
  item_scales <- config$domains$scale_id[match(items$domain_id, config$domains$domain_id)]
  scale_ids <- unique(config$domains$scale_id[config$domains$scale_id %in% item_scales])
  # Illustrate the Rasch item location at p = .625 on the reference scale.
  transforms <- do.call(rbind, lapply(scale_ids, function(id) {
    data.frame(scale_id = id, target = c("person", "item"), m_ref = 0, sd_ref = 1,
               response_probability = c(NA_real_, 0.625),
               source_label = "Synthetisches Rechenbeispiel; keine freigegebene Transformation",
               stringsAsFactors = FALSE)
  }))
  result <- list(
    item_statistics = stats, transformations = transforms,
    definitions = list(
      p_correct = paste0("Illustrativer Anteil korrekt gel\u00f6ster Antworten je Item. Der Nenner umfasst ",
        "die nach der vorgelagerten Auswertungsregel g\u00fcltigen Antworten. Bei mehrstufigen ",
        "Items sind Erfolgskriterium und Nenner vorab festzulegen. Modulmittel sind ungewichtete Itemmittel."),
      logit = "Synthetische Itemschwierigkeiten auf der gemeinsamen Logit-Metrik der jeweiligen Skala.",
      population = "Synthetische Auswertungspopulation der Pilotierungsstudie; keine realen Itemkennwerte."
    ))
  rownames(result$transformations) <- NULL
  validate_main_test_stats(result, config, main_test)
  result
}
