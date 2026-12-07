# Presentation of supplied main-test results. Estimation and transformations
# belong to the upstream analysis; these helpers never infer coefficients.
report_completion_module_table <- function(results) {
  rows <- results$module_statistics
  data.frame(
    "Modul" = rows$label,
    "Skala" = rows$scale_id,
    "Items (N)" = rows$n_items,
    "M L\u00f6sung (%)" = study_number(100 * rows$mean_p_correct),
    "M Logit" = study_number(rows$mean_logit, 2L),
    check.names = FALSE
  )
}

# The original report expresses the person transformation by its reference
# mean and SD. Invert only the supplied person coefficients; item coefficients
# may include an additional response-probability shift and are not a reference
# population distribution.
report_reference_parameters <- function(results, target = "person") {
  if (!identical(target, "person")) {
    stop("Referenzmittelwert und -streuung werden aus der Personentransformation bestimmt.",
         call. = FALSE)
  }
  rows <- results$transformations
  rows <- rows[rows$target == target, , drop = FALSE]
  data.frame(scale_id = rows$scale_id,
             mean = (500 - rows$intercept) / rows$slope,
             sd = 100 / rows$slope, stringsAsFactors = FALSE)
}

# Only these fixed mathematical row labels enter the table as Markdown.
# Configured scale labels and numeric values always pass through the escaping
# and simulation-marking helper, so supplied strings cannot become markup.
report_reference_table_markdown <- function(results, config) {
  reference <- report_reference_parameters(results)
  table <- data.frame(Kennwert = c("$M_{\\mathrm{ref}}$",
                                   "$\\mathit{SD}_{\\mathrm{ref}}$"),
                      check.names = FALSE, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(reference))) {
    table[[i + 1L]] <- report_text_value(
      study_number(c(reference$mean[i], reference$sd[i]), 3L), config)
  }
  names(table) <- c("Kennwert", report_text_value(vapply(reference$scale_id,
    function(id) config$scales[[id]]$label, character(1)), config))
  paste(c("", knitr::kable(table, format = "pipe", row.names = FALSE,
                            align = c("l", rep("r", nrow(reference)))), "", ""),
         collapse = "\n")
}

report_transformation_number <- function(value) {
  if (!is.numeric(value) || is.complex(value) || length(value) != 1L ||
      !is.finite(value)) {
    stop("Transformationskoeffizienten m\u00fcssen einzelne endliche Zahlen sein.", call. = FALSE)
  }
  # Only validated numbers enter TeX. Keep small coefficients visible instead
  # of rounding them to the one/two decimals used in descriptive tables.
  number <- format(value, digits = 15L, scientific = FALSE, trim = TRUE,
                   decimal.mark = ".")
  sub(".", "{,}", number, fixed = TRUE)
}

report_transformation_markdown <- function(results, config) {
  rows <- results$transformations
  blocks <- vapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, , drop = FALSE]
    person <- identical(row$target, "person")
    label <- config$scales[[row$scale_id]]$label
    heading <- report_markdown_text(paste0(label, " (", row$scale_id, ")"))
    equation <- paste0("y_{\\mathrm{", if (person) "Person" else "Item", "}} = ",
      report_transformation_number(row$intercept), " + ",
      report_transformation_number(row$slope), " \\cdot ",
      if (person) "\\theta" else "\\beta")
    paste0("**", heading, ": ", if (person) "Personenf\u00e4higkeit" else "Itemschwierigkeit",
           "**\n\n$$\n", equation, "\n$$\n\n",
           "*Grundlage:* ", report_markdown_text(row$source_label), ".\n\n")
  }, character(1))
  paste(blocks, collapse = "")
}

# These are bibliographic facts, not excerpts from the private report prose.
# The local editorial bibliography requests the sources cited in chapters 1/2;
# the bundled original text only cites the recommendation on school feedback.
report_software_year <- function(config, software) {
  choices <- c("testcenter", "kodierbox", "eatpreptba", "tam", "r")
  if (!is.character(software) || length(software) != 1L || !software %in% choices) {
    stop("Unbekannte Softwarequelle.", call. = FALSE)
  }
  year <- report_editorial_value(config, paste0(software, "_year"))
  # Both IQB applications have the same corporate author. Disambiguate only
  # actual, supplied equal publication years; never invent a study version.
  if (software %in% c("testcenter", "kodierbox")) {
    testcenter_year <- config$editorial$testcenter_year
    kodierbox_year <- config$editorial$kodierbox_year
    if (!is.null(testcenter_year) && !is.null(kodierbox_year) &&
        identical(as.character(testcenter_year), as.character(kodierbox_year))) {
      year <- paste0(year, if (software == "kodierbox") "a" else "b")
    }
  }
  year
}

report_software_citation <- function(config, software) {
  year <- report_software_year(config, software)
  author <- switch(software, testcenter = "IQB", kodierbox = "IQB",
                   eatpreptba = "Franikowski et al.", tam = "Robitzsch et al.", r = "R Core Team")
  paste0(author, ", ", year)
}

report_software_bibliography <- function(config) {
  # Publication metadata verified against the official projects. Supplied
  # years and versions refer to the upstream analysis, not this R session.
  year <- function(software) report_software_year(config, software)
  version <- function(software) report_editorial_value(config, paste0(software, "_version"))
  r_release <- if (is.null(config$editorial$r_version) && !is.null(config$editorial$software_description)) {
    paste0(". Dokumentierter Softwarestand: ", report_editorial_value(config, "software_description"))
  } else paste0(" (Version ", version("r"), ")")
  c(
    paste0("Institut zur Qualit\u00e4tsentwicklung im Bildungswesen (IQB). (", year("testcenter"),
      "). *IQB-Testcenter* (Version ", version("testcenter"), ") [Computer software]. ",
      "GitHub. [Software-Repository](https://github.com/iqb-berlin/testcenter)."),
    paste0("Institut zur Qualit\u00e4tsentwicklung im Bildungswesen (IQB). (", year("kodierbox"),
      "). *IQB-Kodierbox* (Version ", version("kodierbox"), ") [Computer software]. ",
      "GitHub. [Software-Repository](https://github.com/iqb-berlin/coding-box)."),
    if (!identical(config$editorial$recoding_tools, "kodierbox")) paste0(
      "Franikowski, P., Sachse, K. A., Sch\u00e4fer, J. & Schumann, K. (", year("eatpreptba"),
      "). *eatPrepTBA: Prepare IQB Technology Based Assessment (TBA)* ",
      "(Version ", version("eatpreptba"), ") [R-Paket]. ",
      "[Software und Zitation](https://iqb-research.github.io/eatPrepTBA/authors.html)."),
    paste0("Robitzsch, A., Kiefer, T. & Wu, M. (", year("tam"),
      "). *TAM: Test Analysis Modules* (Version ", version("tam"), ") [R-Paket]. ",
      "[Software und Zitation](https://doi.org/10.32614/CRAN.package.TAM)."),
    paste0("R Core Team. (", year("r"),
      "). *R: A language and environment for statistical computing*", r_release,
      " [Computer software]. R Foundation for Statistical Computing. ",
      "[R Project](https://www.R-project.org/)."),
    if (isTRUE(config$editorial$conquest2_dif)) paste0(
      "Wu, M. L., Adams, R. J., Wilson, M. R. & Haldane, S. A. (2007). ",
      "*ACER ConQuest Version 2.0: Generalised Item Response Modelling Software*. ",
      "Australian Council for Educational Research. [Softwarehandbuch](https://research.acer.edu.au/measurement/7/).")
  )
}

report_completion_bibliography <- function(config, include_background = FALSE) {
  entries <- c(kmk2012 = paste0(
    "KMK (2012). *Vereinbarung zur Weiterentwicklung von VERA.* ",
    "Beschluss der Kultusministerkonferenz vom 08.03.2012."))
  if (isTRUE(config$editorial$revised_standards_2022) ||
      (include_background && identical(config$report$subject, "ma"))) {
    maths <- identical(config$report$subject, "ma")
    entries <- c(entries, kmk2022 = paste0(
      "KMK (2022). *Bildungsstandards f\u00fcr das Fach ",
      if (maths) "Mathematik" else "Deutsch", ". Primarbereich.* ",
      "Beschluss der Kultusministerkonferenz vom 15.10.2004 in der Fassung vom 23.06.2022. ",
      "[Bildungsstandards](https://www.kmk.org/fileadmin/Dateien/veroeffentlichungen_beschluesse/",
      "2022/2022_06_23-Bista-Primarbereich-", if (maths) "Mathe" else "Deutsch", ".pdf)."))
  }
  if (include_background) {
    entries <- c(entries, report_software_bibliography(config),
      cohen1960 = paste0("Cohen, J. (1960). A coefficient of agreement for nominal scales. ",
                         "*Educational and Psychological Measurement, 20*(1), 37\u201346."),
      loyd1980 = if (!isTRUE(config$editorial$fixed_anchor_calibration))
        paste0("Loyd, B. H. & Hoover, H. D. (1980). Vertical equating using the Rasch model. ",
                        "*Journal of Educational Measurement, 17*, 179\u2013193."))
    if (identical(config$report$subject, "de")) {
      entries <- c(entries, kmk2005 = paste0("KMK (2005). *Bildungsstandards im Fach Deutsch ",
        "f\u00fcr den Primarbereich.* Beschluss der Kultusministerkonferenz vom 15.10.2004. Luchterhand."))
      if ("DL" %in% config$domains$domain_id) entries <- c(entries, iqb2013a = paste0(
        "IQB (2013a). *Kompetenzstufenmodell zu den Bildungsstandards f\u00fcr das Fach Deutsch ",
        "im Kompetenzbereich \u201eLesen \u2013 mit Texten und Medien umgehen\u201c. Primarbereich.* ",
        "Auf Grundlage des L\u00e4ndervergleichs 2011 \u00fcberarbeiteter Entwurf, Version vom 13. Februar 2013."))
      if ("DH" %in% config$domains$domain_id) entries <- c(entries, iqb2013b = paste0(
        "IQB (2013b). *Kompetenzstufenmodell zu den Bildungsstandards f\u00fcr das Fach Deutsch ",
        "im Kompetenzbereich \u201eSprechen und Zuh\u00f6ren\u201c. Primarbereich.* ",
        "Beschluss der Kultusministerkonferenz vom 04.03.2010; auf Grundlage des L\u00e4ndervergleichs ",
        "2011 \u00fcberarbeiteter Entwurf, Version vom 13. Februar 2013."))
    } else {
      entries <- c(entries,
        # Primary sources: University of Minnesota publisher archive (1984),
        # https://conservancy.umn.edu/bitstreams/632e9a81-983f-4a8f-89c3-80105dbe74b9/download
        # and Wiley https://doi.org/10.1111/j.1745-3984.1993.tb00423.x (1993).
        yen1984 = paste0("Yen, W. M. (1984). Effects of local item dependence on the fit and equating ",
          "performance of the three-parameter logistic model. *Applied Psychological Measurement, 8*(2), ",
          "125\u2013145. [Originalartikel](https://conservancy.umn.edu/bitstreams/632e9a81-983f-4a8f-89c3-80105dbe74b9/download)."),
        yen1993 = paste0("Yen, W. M. (1993). Scaling performance assessments: Strategies for managing local ",
          "item dependence. *Journal of Educational Measurement, 30*(3), 187\u2013213. ",
          "[Originalartikel](https://doi.org/10.1111/j.1745-3984.1993.tb00423.x)."))
    }
  }
  unname(entries[order(entries, method = "radix")])
}
