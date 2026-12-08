add_design_pauses <- function(slots, pauses) {
  if (is.null(pauses)) return(slots)
  fields <- c("booklet_id", "after_testlet_no", "duration_minutes")
  if (!is.data.frame(pauses) || anyDuplicated(names(pauses)) ||
      !setequal(names(pauses), fields)) {
    stop("pauses erwartet genau die Spalten ", paste(fields, collapse = ", "), ".",
         call. = FALSE)
  }
  booklets <- pauses$booklet_id
  if (!is.character(booklets) || !is.null(dim(booklets)) || anyNA(booklets) ||
      any(!nzchar(trimws(booklets))) || any(grepl("[[:cntrl:]]", booklets))) {
    stop("pauses$booklet_id braucht nichtleere Zeichenketten ohne Steuerzeichen.",
         call. = FALSE)
  }
  anchors <- pauses$after_testlet_no
  if (!is.numeric(anchors) || is.complex(anchors) || !is.null(dim(anchors)) ||
      any(!is.finite(anchors)) ||
      any(anchors < 1 | anchors > .Machine$integer.max | anchors != floor(anchors))) {
    stop("pauses$after_testlet_no braucht positive ganze Testlet-Positionen.",
         call. = FALSE)
  }
  minutes <- pauses$duration_minutes
  if (!is.numeric(minutes) || is.complex(minutes) || !is.null(dim(minutes)) ||
      any(!is.finite(minutes) | minutes < 0)) {
    stop("pauses$duration_minutes braucht endliche, nichtnegative Minuten.", call. = FALSE)
  }
  if (!nrow(pauses)) return(slots)

  keys <- paste(booklets, as.integer(anchors), sep = "\r")
  if (anyDuplicated(keys)) {
    stop("Je Testversion und Testlet-Position kann eine Pause angegeben werden.",
         call. = FALSE)
  }
  matched_slots <- match(keys, paste(slots$booklet_id, as.integer(slots$position), sep = "\r"))
  if (anyNA(matched_slots)) {
    i <- which(is.na(matched_slots))[1L]
    stop("Keine Testlet-Position ", anchors[i], " in Testversion ", booklets[i],
         " fuer die Pause gefunden.", call. = FALSE)
  }

  # Positions refer to the original slots, even when several pauses are inserted.
  positions <- as.double(slots$position)
  for (booklet in unique(booklets)) {
    rows <- slots$booklet_id == booklet
    previous_pauses <- findInterval(positions[rows] - 1, sort(anchors[booklets == booklet]))
    positions[rows] <- positions[rows] + previous_pauses
  }
  pause_positions <- positions[matched_slots] + 1
  if (any(c(positions, pause_positions) > .Machine$integer.max)) {
    stop("Die eingefuegten Pausen ueberschreiten den zulaessigen Bereich der Positionen.",
         call. = FALSE)
  }
  slots$position <- as.integer(positions)
  result <- rbind(slots, data.frame(
    booklet_id = booklets, position = as.integer(pause_positions), kind = "pause",
    block_id = NA_character_, duration_minutes = minutes, stringsAsFactors = FALSE
  ))
  result <- result[order(result$booklet_id, result$position), , drop = FALSE]
  rownames(result) <- NULL
  result
}
