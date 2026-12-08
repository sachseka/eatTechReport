test_that("main-test examples support domains, global mathematics and older items", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_mm")) {
    config <- example_report(profile)$config
    data <- example_main_test_data(config)
    expect_s3_class(data, "data.frame")
    expect_true(validate_main_test_data(data, config))
    expect_identical(example_main_test_data(config), data)
    expect_true(any(!data$item_id %in% example_design_data(config)$items$item_id))
    result <- summarise_main_test_data(data, config)
    expect_true(result$source_overlap)
    expect_gt(sum(result$waves$n_items), result$totals$n_items)
    expect_gt(sum(result$modules$n_items), result$totals$n_items)
    expect_equal(sum(result$pool$n_items), result$totals$n_items)
    expect_identical(result$pool$domain_id, config$domains$domain_id)
    if (config$report$subject == "ma") {
      expect_equal(result$totals, data.frame(n_tasks = 10L, n_items = 20L, n_modules = 5L))
      expect_true(all(result$modules$scale_ids == "MO"))
      expect_equal(result$modules$n_items, c(18L, 2L, 2L, 2L, 2L))
    } else {
      expect_equal(result$totals, data.frame(n_tasks = 4L, n_items = 8L, n_modules = 6L))
      expect_equal(result$modules$n_items, c(3L, 2L, 2L, 3L, 2L, 2L))
      expect_equal(result$tasks$n_items[result$tasks$task_id == "DL_T1"], c(2L, 1L, 1L))
    }
  }
})

test_that("summary ordering is independent of input row order", {
  config <- example_report()$config
  data <- example_main_test_data(config)
  expected <- summarise_main_test_data(data, config)
  shuffled <- data[rev(seq_len(nrow(data))), , drop = FALSE]
  expect_identical(summarise_main_test_data(shuffled, config), expected)
  shuffled <- shuffled[, rev(names(shuffled)), drop = FALSE]
  expect_identical(summarise_main_test_data(shuffled, config), expected)
  data$module_position <- data$module_position * 3L
  data$task_position <- data$task_position * 2L
  data$item_position <- data$item_position * 4L
  data$duration_minutes[data$module_id == data$module_id[1L]] <- 0
  expect_true(validate_main_test_data(data, config))
  expect_equal(summarise_main_test_data(data, config)$totals, expected$totals)
})

test_that("optional pilot years support single, multiple or unknown years per item", {
  config <- example_report(pilot_year = 2024L, main_year = 2027L)$config
  data <- example_main_test_data(config)
  data$pilot_year <- NULL
  no_years <- summarise_main_test_data(data, config)
  expect_equal(nrow(no_years$waves), 0L)
  expect_false(no_years$source_overlap)

  first_item <- data$item_id == data$item_id[1L]
  data$pilot_year <- ifelse(first_item, 2026L, NA_integer_)
  one_year <- summarise_main_test_data(data, config)
  expect_identical(one_year$waves$pilot_year, 2026L)
  expect_identical(one_year$waves$n_items, 1L)
  expect_false(one_year$source_overlap)

  data$pilot_year <- lapply(data$pilot_year, function(year) {
    if (is.na(year)) integer() else c(2026L, 2024L)
  })
  rows <- which(first_item)
  data$pilot_year[[rows[1L]]] <- rev(data$pilot_year[[rows[1L]]])
  two_years <- summarise_main_test_data(data, config)
  expect_identical(two_years$waves$pilot_year, c(2024L, 2026L))
  expect_equal(two_years$waves$n_items, c(1L, 1L))
  expect_true(two_years$source_overlap)

  bad <- data
  bad$pilot_year[[rows[1L]]] <- 2026L
  expect_error(validate_main_test_data(bad, config), "dieselben Angaben zu pilot_year")
  bad$pilot_year[[rows[1L]]] <- 2028L
  expect_error(validate_main_test_data(bad, config), "nach main_year")
  for (value in list(Inf, NaN, -1, 0, 2026.5, "2024", matrix(2024L))) {
    bad$pilot_year[[rows[1L]]] <- value
    expect_error(validate_main_test_data(bad, config), "pilot_year.*positive ganze")
  }
})

test_that("unused configured domains have zero counts and domain modules are permitted", {
  config <- example_report()$config
  data <- example_main_test_data(config)
  config$domains <- rbind(config$domains, data.frame(domain_id = "DO", label = "Orthografie", scale_id = "DO"))
  data$module_type <- "domain"
  result <- summarise_main_test_data(data, config)
  expect_equal(result$pool$n_items, c(4L, 4L, 0L))
  expect_equal(result$pool$n_tasks, c(2L, 2L, 0L))
  config$domains <- data.frame(domain_id = c("DO", "DS"), label = c("Orthografie", "Sprachgebrauch"),
                               scale_id = c("DO", "DS"))
  names(config$scales) <- c("DO", "DS")
  expect_setequal(example_main_test_data(config)$domain_id, c("DO", "DS"))
})

test_that("supplied item levels retain zeros and count distinct selected items", {
  for (profile in c("v3_de_lesen_zuhoeren", "v3_ma_mg_mm")) {
    config <- example_report(profile)$config
    data <- example_main_test_data(config)
    result <- summarise_main_test_data(data, config)
    n_items <- length(unique(data$item_id))
    expect_equal(sum(result$item_levels$selection$n_items), n_items)
    expect_gt(sum(result$item_levels$modules$n_items), n_items)
    for (scale_id in unique(config$domains$scale_id)) {
      selected <- result$item_levels$selection[result$item_levels$selection$scale_id == scale_id, ]
      expect_identical(selected$level_label, config$scales[[scale_id]]$level_labels)
      expect_equal(selected$n_items,
        if (profile == "v3_ma_mg_mm") rep(4L, 5L) else c(1L, 1L, 1L, 1L, 0L))
    }
    for (id in result$modules$module_id) {
      expect_equal(sum(result$item_levels$modules$n_items[result$item_levels$modules$module_id == id]),
                     result$modules$n_items[result$modules$module_id == id])
    }
    data$level_label <- NULL
    expect_true(validate_main_test_data(data, config))
    expect_null(summarise_main_test_data(data, config)$item_levels)
    result$item_levels <- NULL
    expect_identical(summarise_main_test_data(data, config), result)
  }
})

test_that("item-level summaries follow scale labels and filter mixed-domain modules", {
  config <- example_report()$config
  data <- example_main_test_data(config)
  extra <- data[which(data$item_id == "DL_P01")[1L], , drop = FALSE]
  target <- data[which(data$module_id == "DH_BM")[1L], , drop = FALSE]
  module_fields <- c("module_id", "module_label", "module_type", "module_position", "duration_minutes")
  extra[module_fields] <- target[module_fields]
  extra$task_position <- 3L
  data <- rbind(data, extra)
  config$scales$DL$level_labels <- c("IV", "III", "II", "Ib", "Ia")
  result <- summarise_main_test_data(data, config)$item_levels
  expect_identical(result$selection$level_label[result$selection$scale_id == "DL"],
                   config$scales$DL$level_labels)
  mixed <- result$modules[result$modules$module_id == "DH_BM", ]
  expect_equal(sum(mixed$n_items[mixed$scale_id == "DL"]), 1L)
  expect_equal(sum(mixed$n_items[mixed$scale_id == "DH"]), 3L)
  expect_equal(mixed$n_items[mixed$scale_id == "DL" & mixed$level_label == "Ia"], 1L)
  # Changing population cuts must never reassign item levels.
  config$scales$DL$cuts <- c(0, 1, 2, 3)
  expect_identical(summarise_main_test_data(data, config)$item_levels, result)
})

test_that("supplied item levels require consistent valid assignments on each scale", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  rows <- original$item_id == original$item_id[1L]
  bad <- original
  bad$level_label[1L] <- "II"
  expect_error(validate_main_test_data(bad, config), "dieselbe level_label")
  for (value in list(NA_character_, "", " ", "invalid\nlabel", "unknown")) {
    bad <- original
    bad$level_label[rows] <- value
    expect_error(validate_main_test_data(bad, config), "level_label.*(Fehlwerte|unbekannte Stufen)")
  }
  config$scales$DL$level_labels <- c("reading_low", "reading_high")
  original$level_label[original$domain_id == "DL"] <- "reading_low"
  expect_true(validate_main_test_data(original, config))
  dh_item <- original$item_id[original$domain_id == "DH"][1L]
  original$level_label[original$item_id == dh_item] <- "reading_low"
  expect_error(validate_main_test_data(original, config), "unbekannte Stufen fuer Skala DH")
  config$scales$DL$level_labels <- NULL
  expect_error(validate_main_test_data(original, config), "level_labels muss Stufenbezeichnungen")
})

test_that("flat main-test rows reject duplicate links and inconsistent item and module details", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  expect_error(validate_main_test_data(rbind(original, original[1L, ]), config),
               "doppelte Modul-Item-Zuordnungen")
  bad <- original
  bad$domain_id[1L] <- "unknown"
  expect_error(validate_main_test_data(bad, config), "unbekannte IDs")
  bad <- original
  bad$task_id[1L] <- "another task"
  expect_error(validate_main_test_data(bad, config), "je item_id dieselbe task_id")
  for (field in c("module_label", "module_type", "module_position", "duration_minutes")) {
    bad <- original
    bad[[field]][1L] <- switch(field, module_label = "Another label",
                                module_type = "domain", module_position = 99L, duration_minutes = 2)
    expect_error(validate_main_test_data(bad, config), "je module_id dieselbe")
  }
})

test_that("task labels, domains and module positions preserve task identity", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  rows <- original$item_id == original$item_id[1L]
  bad <- original
  bad$task_label[rows] <- "Different task"
  expect_error(validate_main_test_data(bad, config), "je task_id dieselbe task_label und domain_id")
  bad <- original
  bad$domain_id[rows] <- "DH"
  expect_error(validate_main_test_data(bad, config), "je task_id dieselbe task_label und domain_id")
  bad <- original
  bad$task_position[2L] <- 3L
  expect_error(validate_main_test_data(bad, config), "genau eine task_position")
  bad <- original
  bad$task_position[3L] <- 1L
  expect_error(validate_main_test_data(bad, config), "doppelte Aufgabenpositionen")
  bad <- original
  bad$item_position[2L] <- 1L
  expect_error(validate_main_test_data(bad, config), "doppelte Itempositionen")
  bad <- original
  bad$module_position[bad$module_position == 2L] <- 1L
  expect_error(validate_main_test_data(bad, config), "doppelte Modulpositionen")
})

test_that("main-test schema rejects missing, malformed and unsupported input", {
  config <- example_report()$config
  original <- example_main_test_data(config)
  for (bad in list(original[-1L], cbind(original, extra = 1L),
                   original[FALSE, ], list(module_items = original))) {
    expect_error(validate_main_test_data(bad, config), "main_test braucht eine nichtleere Tabelle")
  }
  bad <- original
  bad$duration_minutes <- matrix(1, nrow(bad), 2L)
  expect_error(validate_main_test_data(bad, config), "eindimensionale Spalten")
  for (value in list(NA_real_, Inf, -1, 0, 0.5)) {
    for (field in c("module_position", "task_position", "item_position")) {
      bad <- original
      bad[[field]][1L] <- value
      expect_error(validate_main_test_data(bad, config), "positive ganze Zahlen")
    }
  }
  for (value in list(NA_real_, Inf, -1)) {
    bad <- original
    bad$duration_minutes[1L] <- value
    expect_error(validate_main_test_data(bad, config), "nichtnegative Minuten")
  }
  for (value in list(NA_character_, "", " ", "bad\nlabel")) {
    bad <- original
    bad$module_label[1L] <- value
    expect_error(validate_main_test_data(bad, config), "Zeichenketten ohne Fehlwerte")
  }
  bad <- original
  bad$module_type[1L] <- "inferred"
  expect_error(validate_main_test_data(bad, config), "module_type erlaubt nur")
  bad_config <- config
  bad_config$domains <- NULL
  expect_error(validate_main_test_data(original, bad_config), "config.*domains")
  bad_config <- config
  bad_config$report$main_year <- NULL
  expect_error(validate_main_test_data(original, bad_config), "main_year.*Jahreszahl")
  bad_config <- config
  bad_config$report$main_year <- "2027"
  expect_error(validate_main_test_data(original, bad_config), "main_year.*positive ganze")
})
