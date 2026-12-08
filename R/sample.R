# Internal helpers for the pilot-study sample. The supplied PVs identify the
# analysis membership for each scale.

example_sample_data <- function(input) {
  population <- analysis_population_from_pvs(input$data$pvs)
  analysis_ids <- unique(population$person_id)
  extra_ids <- c("demo_participation_only_01", "demo_participation_only_02")
  if (any(extra_ids %in% analysis_ids)) {
    stop("Die synthetischen Zusatz-IDs sind bereits in der Auswertungsstichprobe vorhanden.",
         call. = FALSE)
  }
  person_ids <- c(analysis_ids, extra_ids)
  class_indices <- rep(1:3, length.out = length(person_ids))
  lands <- c("Beispielland A", "Beispielland B", "Beispielland C")
  values <- function(categories) {
    factor(rep(c(categories, NA_character_), length.out = length(person_ids)),
           levels = categories)
  }
  ages <- 8 + (seq_along(person_ids) %% 7L) / 10
  ages[seq_along(ages) %% 7L == 0L] <- NA_real_
  sample <- data.frame(
    person_id = person_ids, land = lands[c(1L, 1L, 2L)[class_indices]],
    class_id = sprintf("demo_class_%02d", class_indices),
    participation_status = "usable", age = ages,
    gender = values(c("m\u00e4nnlich", "weiblich", "divers")),
    family_language = values(c("immer Deutsch", "Deutsch und eine andere Sprache",
                               "meistens eine andere Sprache")),
    altered_conditions = rep(c(TRUE, FALSE, NA), length.out = length(person_ids))
  )
  class_counts <- data.frame(land = lands, n_requested_classes = c(2L, 0L, 1L),
                             n_participating_classes = c(2L, 1L, 0L))
  items <- input$data$design$items
  eligible <- sample_item_analysis_sizes(input, population)
  item_responses <- list(
    counts = data.frame(item_id = items$item_id,
                        n_valid = pmax(0, eligible - ((seq_len(nrow(items)) - 1L) %% 4L))),
    definition = paste(
      "Im synthetischen Beispiel bezeichnet Nvalid die Anzahl eindeutig",
      "zugeordneter, bewertbarer Antworten aus der Auswertungspopulation",
      "der jeweiligen Skala. Nicht vorgelegte Items und ausgelassene oder",
      "sonstige nicht bewertbare Antworten werden in diesem Beispiel nicht mitgez\u00e4hlt."
    )
  )
  list(sample = sample, class_counts = class_counts, item_responses = item_responses)
}

validate_sample_data <- function(sample, input) {
  fail <- function(message) stop(message, call. = FALSE)
  table <- function(x, required, label, optional = character()) {
    if (!is.data.frame(x) || !nrow(x) || anyDuplicated(names(x)) ||
        !all(required %in% names(x)) || any(!names(x) %in% c(required, optional))) {
      fail(paste0(label, " erwartet eine Tabelle mit: ", paste(required, collapse = ", "),
                  if (length(optional)) paste0(". Optional: ", paste(optional, collapse = ", ")),
                  "."))
    }
    if (any(vapply(x, function(column) !is.atomic(column) || !is.null(dim(column)) ||
                   length(column) != nrow(x), logical(1)))) {
      fail(paste0(label, " braucht einfache Spalten ohne Matrix- oder Listenwerte."))
    }
  }
  text <- function(x, label, unique = FALSE) {
    if (!(is.character(x) || is.factor(x)) || anyNA(x) || any(!nzchar(trimws(x))) ||
        any(grepl("[[:cntrl:]]", x)) || (unique && anyDuplicated(x))) {
      fail(paste0(label, " braucht nichtleere Zeichenketten ohne Fehlwerte",
                  if (unique) " oder Duplikate" else "", "."))
    }
  }
  counts <- function(x, label) {
    if (!is.numeric(x) || any(!is.finite(x) | x < 0 | x != floor(x))) {
      fail(paste0(label, " braucht vollstaendige nichtnegative ganze Zahlen."))
    }
  }
  table(sample, c("person_id", "land", "class_id"), "data$sample",
        c("participation_status", "age", "gender", "family_language",
          "altered_conditions", "altered_conditions_reason"))
  text(sample$person_id, "sample$person_id", unique = TRUE)
  text(sample$land, "sample$land")
  text(sample$class_id, "sample$class_id")
  status <- sample[["participation_status"]]
  if (!is.null(status) && (!(is.character(status) || is.factor(status)) ||
      any(!status %in% c("usable", "only_missing", "technical_failure")))) {
    fail("sample$participation_status erwartet usable, only_missing oder technical_failure.")
  }
  participants <- sample_participants(sample)
  population <- analysis_population_from_pvs(input$data$pvs)
  analysis_ids <- unique(population$person_id)
  if (any(!analysis_ids %in% participants$person_id)) {
    fail("Die Auswertungsstichprobe aus data$pvs enthaelt Personen ohne dokumentierte Teilnahme in data$sample.")
  }

  class_counts <- input$data[["class_counts"]]
  if (!is.null(class_counts)) {
    table(class_counts, c("land", "n_requested_classes", "n_participating_classes"),
          "data$class_counts")
    text(class_counts$land, "class_counts$land", unique = TRUE)
    counts(class_counts$n_requested_classes, "class_counts$n_requested_classes")
    counts(class_counts$n_participating_classes, "class_counts$n_participating_classes")
    if (any(!sample$land %in% class_counts$land)) {
      fail("data$class_counts muss alle Laender aus data$sample enthalten.")
    }
    if (any(class_counts$n_participating_classes <
            sample_participating_classes(participants, class_counts$land))) {
      fail("class_counts$n_participating_classes unterschreitet die Zahl der Klassen mit dokumentierter Teilnahme.")
    }
  }

  responses <- input$data[["item_responses"]]
  if (!is.null(responses)) {
    if (!is.list(responses) || is.data.frame(responses) || anyDuplicated(names(responses)) ||
        !setequal(names(responses), c("counts", "definition"))) {
      fail("data$item_responses erwartet counts und definition.")
    }
    table(responses$counts, c("item_id", "n_valid"), "item_responses$counts")
    text(responses$counts$item_id, "item_responses$counts$item_id", unique = TRUE)
    items <- input$data$design$items$item_id
    if (!setequal(responses$counts$item_id, items)) {
      fail("item_responses$counts muss jedes Inventaritem genau einmal enthalten.")
    }
    n_valid <- responses$counts$n_valid[match(items, responses$counts$item_id)]
    counts(n_valid, "item_responses$counts$n_valid")
    if (any(n_valid > sample_item_analysis_sizes(input, population))) {
      fail("Nvalid darf die Anzahl der Auswertungspersonen der zugehoerigen Skala nicht uebersteigen.")
    }
    if (!is.character(responses$definition) || length(responses$definition) != 1L ||
        !is.null(dim(responses$definition))) {
      fail("item_responses$definition braucht genau einen Text zur Bezugsmenge und Fehlwertregel.")
    }
    text(responses$definition, "item_responses$definition")
  }

  age <- sample[["age"]]
  if (!is.null(age) && !(is.logical(age) && all(is.na(age))) &&
      (!is.numeric(age) || any(is.nan(age)) ||
       any(!is.na(age) & (!is.finite(age) | age <= 0)))) {
    fail("sample$age braucht positive Altersangaben in Jahren oder NA.")
  }
  for (field in c("gender", "family_language", "altered_conditions", "altered_conditions_reason")) {
    value <- sample[[field]]
    if (is.null(value) || (is.logical(value) && (field == "altered_conditions" || all(is.na(value))))) next
    if (!(is.character(value) || is.factor(value))) {
      fail(paste0("sample$", field, " braucht Textwerte oder NA."))
    }
    categories <- if (is.factor(value)) levels(value) else unique(value[!is.na(value)])
    text(categories, paste0("sample$", field))
    if (field == "gender" && any(!categories %in% sample_gender_categories())) {
      fail("sample$gender erwartet m\u00e4nnlich, weiblich oder divers; Codes werden nicht automatisch umgedeutet.")
    }
    if (field != "altered_conditions_reason" && "keine Angabe" %in% categories) {
      fail(paste0("sample$", field, ": 'keine Angabe' wird aus NA erzeugt."))
    }
  }

  reason <- sample[["altered_conditions_reason"]]
  excluded <- sample$person_id[!is.na(reason)]
  if (any(!excluded %in% participants$person_id | excluded %in% analysis_ids)) {
    fail("sample$altered_conditions_reason ist nur fuer Teilnehmende ohne PVs zulaessig.")
  }
  condition_rule <- input$config$editorial$changed_conditions_included
  if (!is.null(condition_rule)) {
    conditions <- sample[["altered_conditions"]]
    if (is.null(conditions) || any(!sample_category_levels(conditions) %in% c("ja", "nein"))) {
      fail("changed_conditions_included braucht sample$altered_conditions mit TRUE/FALSE oder den Kategorien 'ja' und 'nein'.")
    }
    changed <- sample$person_id[which(sample_category_values(conditions) == "ja")]
    if (identical(condition_rule, FALSE) && any(changed %in% analysis_ids)) {
      fail("changed_conditions_included = FALSE widerspricht den PVs fuer Personen mit veraenderten Testbedingungen.")
    }
  }
  invisible(TRUE)
}

sample_participants <- function(sample) {
  sample <- as.data.frame(sample)
  if (!"participation_status" %in% names(sample)) return(sample)
  sample[sample$participation_status == "usable", , drop = FALSE]
}

sample_participating_classes <- function(participants, lands) {
  classes <- unique(participants[c("land", "class_id")])
  tabulate(match(classes$land, lands), nbins = length(lands))
}

sample_item_analysis_sizes <- function(input, population) {
  items <- input$data$design$items
  domains <- input$config$domains
  scales <- domains$scale_id[match(items$domain_id, domains$domain_id)]
  vapply(scales, function(scale_id) sum(population$scale_id == scale_id), integer(1))
}

summarise_sample_data <- function(sample, input) {
  validate_sample_data(sample, input)
  persons <- sample_participants(sample)
  population <- analysis_population_from_pvs(input$data$pvs)
  analysis <- persons$person_id %in% population$person_id
  class_counts <- input$data[["class_counts"]]
  lands <- if (is.null(class_counts)) sort(unique(as.character(sample$land)), method = "radix") else {
    as.character(class_counts$land)
  }
  by_state <- data.frame(
    state_id = lands, label = lands,
    n_requested_classes = if (is.null(class_counts)) NA_integer_ else class_counts$n_requested_classes,
    n_participating_classes = if (is.null(class_counts)) sample_participating_classes(persons, lands) else {
      class_counts$n_participating_classes
    },
    n_participants = tabulate(match(persons$land, lands), nbins = length(lands)),
    n_analysis_persons = tabulate(match(persons$land[analysis], lands), nbins = length(lands))
  )
  by_state$n_not_analysed <- by_state$n_participants - by_state$n_analysis_persons
  totals <- as.data.frame(lapply(by_state[setdiff(names(by_state), c("state_id", "label"))], sum))
  by_state$participant_percent <- 100 * by_state$n_participants / totals$n_participants
  by_state$analysis_percent <- 100 * by_state$n_analysis_persons / totals$n_analysis_persons
  by_scale <- data.frame(
    scale_id = names(input$config$scales),
    n_analysis_persons = vapply(names(input$config$scales), function(scale_id) {
      sum(population$scale_id == scale_id)
    }, integer(1)), row.names = NULL
  )
  status <- sample[["participation_status"]]
  registrations <- if (!is.null(status)) {
    data.frame(n_registered = length(status), n_only_missing = sum(status == "only_missing"),
               n_technical_failure = sum(status == "technical_failure"))
  }
  reason <- as.character(sample[["altered_conditions_reason"]])
  condition_exclusions <- if ("altered_conditions_reason" %in% names(sample)) {
    list(n_persons = sum(!is.na(reason)), reasons = unique(reason[!is.na(reason)]))
  }
  conditions_participants <- if (identical(input$config$editorial$changed_conditions_included, FALSE)) {
    summarise_sample_categories(sample_category_values(persons$altered_conditions),
                                c("ja", "nein"), "Ver\u00e4nderte Testbedingungen")
  }
  response <- summarise_sample_responses(input, population)
  list(totals = totals, by_state = by_state, by_scale = by_scale,
       registrations = registrations, condition_exclusions = condition_exclusions,
       response_counts = response$counts, responses_by_domain = response$by_domain,
       responses_overall = response$overall, response_definition = response$definition,
       changed_conditions_participants = conditions_participants,
       characteristics = summarise_sample_characteristics(persons[analysis, , drop = FALSE], lands))
}

summarise_sample_responses <- function(input, population) {
  item_responses <- input$data[["item_responses"]]
  if (is.null(item_responses)) return(NULL)
  items <- as.data.frame(input$data$design$items)
  responses <- items[c("item_id", "domain_id", "role")]
  responses$n_valid <- item_responses$counts$n_valid[
    match(responses$item_id, item_responses$counts$item_id)]
  responses$n_eligible <- sample_item_analysis_sizes(input, population)
  response_row <- function(x) {
    data.frame(n_items = length(x), min = min(x), median = stats::median(x), max = max(x))
  }
  groups <- unique(responses[c("domain_id", "role")])
  by_domain <- do.call(rbind, lapply(seq_len(nrow(groups)), function(i) {
    group <- groups[i, , drop = FALSE]
    rows <- responses$domain_id == group$domain_id & responses$role == group$role
    cbind(group, response_row(responses$n_valid[rows]))
  }))
  overall <- do.call(rbind, lapply(unique(responses$role), function(role) {
    cbind(data.frame(role = role), response_row(responses$n_valid[responses$role == role]))
  }))
  rownames(by_domain) <- rownames(overall) <- NULL
  list(counts = responses, by_domain = by_domain, overall = overall,
       definition = item_responses$definition)
}

sample_gender_categories <- function() c("m\u00e4nnlich", "weiblich", "divers")

sample_category_values <- function(x) {
  if (is.logical(x)) return(ifelse(x, "ja", "nein"))
  as.character(x)
}

sample_category_levels <- function(x) {
  if (is.logical(x)) return(c("ja", "nein"))
  if (is.factor(x)) return(levels(x))
  sort(unique(x[!is.na(x)]), method = "radix")
}

summarise_sample_characteristics <- function(persons, lands) {
  result <- list(age = NULL, gender = NULL, family_language = NULL,
                 changed_conditions = NULL, family_language_by_state = NULL)
  age <- persons[["age"]]
  if (!is.null(age)) {
    valid <- age[!is.na(age)]
    result$age <- data.frame(label = "Alter (Jahre)", n = length(age),
                             n_valid = length(valid), n_missing = sum(is.na(age)),
                             mean = if (length(valid)) mean(valid) else NA_real_,
                             sd = if (length(valid) >= 2L) stats::sd(valid) else NA_real_)
  }
  gender <- persons[["gender"]]
  if (!is.null(gender)) {
    result$gender <- summarise_sample_categories(as.character(gender), sample_gender_categories(),
                                                 "Geschlecht")
  }
  family_language <- persons[["family_language"]]
  if (!is.null(family_language)) {
    categories <- sample_category_levels(as.character(family_language))
    if (is.factor(family_language)) categories <- levels(family_language)
    values <- as.character(family_language)
    result$family_language <- summarise_sample_categories(values, categories, "Familiensprache")
    result$family_language_by_state <- do.call(rbind, lapply(lands, function(land) {
      data.frame(state_id = land, state_label = land,
                 summarise_sample_categories(values[persons$land == land], categories, "Familiensprache"))
    }))
    rownames(result$family_language_by_state) <- NULL
  }
  conditions <- persons[["altered_conditions"]]
  if (!is.null(conditions)) {
    categories <- sample_category_levels(conditions)
    if (all(categories %in% c("ja", "nein"))) categories <- c("ja", "nein")
    result$changed_conditions <- summarise_sample_categories(sample_category_values(conditions),
                                                            categories, "Ver\u00e4nderte Testbedingungen")
  }
  result
}

summarise_sample_categories <- function(values, categories, label) {
  count <- tabulate(match(values, categories), nbins = length(categories))
  count <- c(count, sum(is.na(values)))
  data.frame(label = label, category = c(categories, "keine Angabe"), n = count,
             denominator = length(values),
             percent = if (length(values)) 100 * count / length(values) else NA_real_)
}
