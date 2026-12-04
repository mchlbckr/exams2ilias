args <- commandArgs(trailingOnly = TRUE)
if(length(args) < 2L) {
  stop("Usage: Rscript check-export.R OUT_DIR EXERCISE.Rmd [EXERCISE.Rmd ...]",
    call. = FALSE)
}

for(package in c("exams2ilias", "xml2")) {
  if(!requireNamespace(package, quietly = TRUE)) {
    stop("Missing R package: ", package, call. = FALSE)
  }
}
cat("Using exams2ilias ", as.character(utils::packageVersion("exams2ilias")),
  " from ", find.package("exams2ilias"), "\n", sep = "")

files <- normalizePath(args[-1L], mustWork = TRUE)
if(any(dir.exists(files) | !grepl("\\.[Rr]md$", files))) {
  stop("Inputs must be local R Markdown exercise files.", call. = FALSE)
}

outdir <- args[1L]
if(!dir.exists(outdir) && !dir.create(outdir, recursive = TRUE)) {
  stop("Cannot create output directory: ", outdir, call. = FALSE)
}
name <- "ilias_authoring_check"
pool <- paste0(name, "_qpl")
zipfile <- file.path(outdir, paste0(pool, ".zip"))
if(file.exists(zipfile)) stop("Refusing to overwrite: ", zipfile, call. = FALSE)

n <- 5L
set.seed(42)
export_warnings <- character()
result <- withCallingHandlers(
  exams2ilias::exams2ilias(files, n = n, dir = outdir, name = name),
  warning = function(w) {
    export_warnings <<- c(export_warnings, conditionMessage(w))
  }
)
if(!file.exists(zipfile)) stop("Export did not create an ILIAS ZIP.", call. = FALSE)

qti <- xml2::read_xml(unz(zipfile, paste0(pool, "/", name, "_qti.xml")))
qpl <- xml2::read_xml(unz(zipfile, paste0(pool, "/", name, "_qpl.xml")))
items <- xml2::xml_find_all(qti, "/questestinterop/item")
ids <- xml2::xml_attr(items, "ident")
refs <- xml2::xml_attr(xml2::xml_find_all(qpl, "/ContentObject/PageObject/PageContent/Question"), "QRef")
if(length(ids) != n * length(files) || anyNA(ids) || anyDuplicated(ids) ||
    !identical(ids, refs)) {
  stop("Unexpected item count, IDs, or question-page references.", call. = FALSE)
}

fail <- function(message) {
  stop(message, "\nCheck the exams2ilias installation reported above.", call. = FALSE)
}

variants <- unlist(result, recursive = FALSE, use.names = FALSE)
variant_ids <- vapply(variants, function(x) x$metainfo$id, character(1))

for(i in seq_along(items)) {
  item <- items[[i]]
  type <- xml2::xml_text(xml2::xml_find_first(item,
    "./itemmetadata/qtimetadata/qtimetadatafield[fieldlabel='QUESTIONTYPE']/fieldentry"))
  if(identical(type, "NUMERIC QUESTION")) {
    rule <- xml2::xml_find_all(item, "./resprocessing/respcondition[setvar]")
    bounds <- xml2::xml_find_all(rule, "./conditionvar/vargte | ./conditionvar/varlte")
    points <- as.numeric(xml2::xml_text(xml2::xml_find_all(rule, "./setvar")))
    if(length(rule) != 1L || !identical(xml2::xml_name(bounds), c("vargte", "varlte")) ||
        length(points) != 1L || !is.finite(points) || points <= 0) {
      fail("Standalone numeric question has no single positive scoring rule with direct bounds.")
    }
  }
  if(identical(type, "CLOZE QUESTION")) {
    meta <- variants[[match(ids[i], variant_ids)]]$metainfo
    expected <- meta$clozetype
    gaps <- xml2::xml_find_all(item, "./presentation/flow/response_num | ./presentation/flow/response_str")
    gap_ids <- xml2::xml_attr(gaps, "ident")
    gap_index <- match(gap_ids, paste0("gap_", seq_along(expected) - 1L))
    if(length(gaps) != length(expected) || anyNA(gap_index) || anyDuplicated(gap_index)) {
      fail("Cloze question has missing, duplicated, or unexpected gap IDs.")
    }

    scores <- xml2::xml_find_all(item, "./resprocessing/respcondition[setvar]")
    keys <- xml2::xml_find_first(scores, "./conditionvar/varequal")
    points <- as.numeric(xml2::xml_text(xml2::xml_find_first(scores, "./setvar")))
    for(j in seq_along(gaps)) {
      gap <- gaps[[j]]
      scored <- which(xml2::xml_attr(keys, "respident") == gap_ids[j])
      values <- xml2::xml_text(keys[scored])
      if(!length(scored) || any(!is.finite(points[scored]))) {
        fail("Cloze gap is missing a scoring key or has invalid points.")
      }

      subtype <- expected[gap_index[j]]
      if(subtype == "num") {
        fib <- xml2::xml_find_first(gap, "./render_fib")
        low <- as.numeric(xml2::xml_attr(fib, "minnumber"))
        high <- as.numeric(xml2::xml_attr(fib, "maxnumber"))
        values <- as.numeric(values)
        if(xml2::xml_name(gap) != "response_num" || any(!is.finite(c(low, high, values))) ||
            any(values < low | values > high)) {
          fail("Cloze numeric answer is missing valid tolerance bounds.")
        }
      } else if(subtype %in% c("schoice", "mchoice")) {
        labels <- xml2::xml_text(xml2::xml_find_all(gap, "./render_choice/response_label/material/mattext"))
        if(!length(labels) || !setequal(labels, values) ||
            (subtype == "schoice" && sum(points[scored] > 0) > 1L)) {
          fail("Cloze choices and scoring keys do not agree.")
        }
      }
    }
  }
}

presentation <- xml2::xml_text(xml2::xml_find_all(items, "./presentation"))
if(any(grepl("data:text/csv;base64,", presentation, fixed = TRUE))) {
  fail("A CSV is still embedded as a data URL rather than a native ILIAS download.")
}
file_items <- xml2::xml_find_all(qpl, "/ContentObject/PageObject/PageContent/FileList/FileItem")
if(length(file_items)) {
  file_ids <- xml2::xml_attr(xml2::xml_find_first(file_items, "./Identifier"), "Entry")
  filenames <- xml2::xml_text(xml2::xml_find_first(file_items, "./Location"))
  members <- unzip(zipfile, list = TRUE)$Name
  paths <- paste0(pool, "/objects/", file_ids, "/", filenames)
  if(anyNA(file_ids) || anyNA(filenames) || anyDuplicated(file_ids) || !all(paths %in% members)) {
    fail("A native file-list entry has a missing or ambiguous ZIP member.")
  }
}

cat("Local ZIP check passed:", length(ids), "questions;",
  length(export_warnings), "export warnings.\n")
if(length(export_warnings)) {
  cat("Review these warnings before using the ZIP:\n")
  writeLines(paste0("- ", unique(export_warnings)))
}
cat(normalizePath(zipfile), "\n")
cat("Scoring and presentation still need review in ILIAS.\n")
