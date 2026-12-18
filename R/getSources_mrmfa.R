#' Get Sources mrmfa
#'
#' Collects the sources of all calcFunctions that are called in fullMFA
#' and their respective bibtex entries in SOURCE_INFO.txt if available
#' Saves a table with the calcFunctions, source names and bibtex keys as csv
#' Saves all bibtex entries in a .bib file
#'
#' Sources are collected from the madrat dependency graph with the following rules,
#' to exclude sources that only enter via weights or reference data:
#' \itemize{
#'   \item Other calcFunctions called in fullMFA are not followed, as their sources are listed separately.
#'     The same applies to calcPopulation and calcGDP from mrdrivers.
#'   \item Dependencies of read functions (i.e. calls in convert/correct/download functions) are not followed.
#'   \item Flag \code{"!# @@sourceexclude calcX"} in the body of a calcFunction: its call to calcX is not followed.
#'   \item Flag \code{"!# @@sourcekeep calcX"}: its call to calcX is followed, even if calcX is called in fullMFA.
#' }
#' Flag \code{"!# @@mainsource SourceA SourceB"} in the body of a calcFunction marks its main sources,
#' which are written to separate columns. Without this flag, all sources are main sources.
#'
#' @author Leonie Schweiger
#'
#' @importFrom tibble as_tibble_row
#' @importFrom dplyr bind_rows
#' @importFrom dplyr across
#' @importFrom dplyr everything
#' @importFrom utils write.csv
#' @export
getSources_mrmfa <- function() {
  # get mapping of parameters to calcFunctions in fullMFA
  mapping <- extract_calc_output_calls(fullMFA)
  calcs <- unique(mapping$CalcFunction)

  graph <- getMadratGraph(packages = getConfig("packages"), globalenv = getConfig("globalenv"))
  flags <- getSourceFlags(graph)

  sources <- lapply(stats::setNames(nm = calcs), function(calc) {
    boundaries <- calcs
    if (!calc %in% c("calcCoPopulation", "calcCoGDP")) {
      boundaries <- c(boundaries, "calcPopulation", "calcGDP")
    }
    collectSources(calc, edges = graph, boundaries = boundaries,
                   exclude = flags$sourceexclude, keep = flags$sourcekeep)
  })

  mainSources <- lapply(stats::setNames(nm = calcs), function(calc) {
    flagged <- flags$mainsource[[calc]]
    if (is.null(flagged)) {
      return(sources[[calc]])
    }
    missing <- setdiff(flagged, sources[[calc]])
    if (length(missing) > 0) {
      warning("Main sources flagged in ", calc, " are not among its sources: ", paste(missing, collapse = ", "))
    }
    intersect(flagged, sources[[calc]])
  })

  # bibtex entries of each source from SOURCE_INFO.txt
  bibtex <- lapply(stats::setNames(nm = unique(unlist(sources))), function(sourceName) {
    sourceFile <- find_source_info(madrat:::getSourceFolder(sourceName, subtype = NULL))
    if (is.na(sourceFile) || !file.exists(sourceFile)) {
      return(character(0))
    }
    extract_bib_entries_from_text(paste(readLines(sourceFile, warn = FALSE), collapse = "\n"))
  })
  bibtexString <- function(sourceNames) {
    keys <- unlist(lapply(bibtex[sourceNames], get_bibtex_key))
    if (length(keys) == 0) "" else paste0("[@", keys, "]", collapse = ", ")
  }

  table <- do.call(rbind, lapply(seq_len(nrow(mapping)), function(i) {
    calc <- mapping$CalcFunction[i]
    main <- mainSources[[calc]]
    other <- setdiff(sources[[calc]], main)
    data.frame(
      Filename = mapping$Filename[i],
      CalcFunction = calc,
      MainSource = paste(main, collapse = ", "),
      MainBibtex = bibtexString(main),
      Source = paste(other, collapse = ", "),
      Bibtex = bibtexString(other)
    )
  }))
  table <- table[order(table$Filename), ]

  write.csv(table, "mrmfa_sources.csv", row.names = FALSE)
  writeLines(unique(unlist(bibtex)), "mrmfa_sources.bib")
}

# Read madrat flags (e.g. "!# @mainsource SourceA") from the dependency graph,
# with function names stripped of their package prefix
getSourceFlags <- function(graph) {
  flags <- attr(graph, "flags")[c("mainsource", "sourceexclude", "sourcekeep")]
  flags <- lapply(flags, function(x) {
    if (is.null(x)) {
      return(list())
    }
    x <- lapply(x, function(entries) entries[entries != ""])
    stats::setNames(x, sub("^.*:::", "", names(x)))
  })
  stats::setNames(flags, c("mainsource", "sourceexclude", "sourcekeep"))
}

# Collect all sources (read functions) the target function depends on.
# edges: data.frame with columns "from" and "to" (madrat graph)
# boundaries: functions which are not followed (except the target itself)
# exclude, keep: named lists (calling function -> called functions) of edges to drop / to follow despite boundaries
collectSources <- function(target, edges, boundaries, exclude = list(), keep = list()) {
  edgeId <- function(from, to) paste(from, to, sep = "->")
  .flaggedEdges <- function(flagList) {
    unlist(lapply(names(flagList), function(caller) edgeId(flagList[[caller]], caller)))
  }
  ids <- edgeId(edges$from, edges$to)
  isBlocked <- edges$from %in% setdiff(boundaries, target) & !(ids %in% .flaggedEdges(keep))
  edges <- edges[!startsWith(edges$to, "read") & !(ids %in% .flaggedEdges(exclude)) & !isBlocked, ]

  visited <- target
  frontier <- target
  while (length(frontier) > 0) {
    frontier <- setdiff(edges$from[edges$to %in% frontier], visited)
    visited <- c(visited, frontier)
  }
  sort(sub("^read", "", grep("^read", setdiff(visited, target), value = TRUE)))
}

# Get the SOURCE_INFO.txt from the newest version of the source folder
find_source_info <- function(sourceFolder) {
  # Case 1 — SOURCE_INFO.txt directly in folder
  direct_file <- file.path(sourceFolder, "SOURCE_INFO.txt")
  if (file.exists(direct_file)) {
    return(direct_file)
  }

  # Case 2 — versioned subfolders: v1, v1.0, v1.2.3, v10, etc.
  subdirs <- list.dirs(sourceFolder, full.names = TRUE, recursive = FALSE)
  basenames <- basename(subdirs)

  # Match folders that start with "v" followed by digits/dots
  # Examples allowed: v1, v2.0, v1.2.3, v2023.10.15
  version_dirs <- grep("^v[0-9]+(\\.[0-9]+)*$", basenames, value = TRUE)

  if (length(version_dirs) == 0) {
    return(NA_character_)
  }

  # Extract version numbers (remove leading "v") and pick the highest version
  parsed_versions <- numeric_version(sub("^v", "", version_dirs))
  best_version <- version_dirs[which(parsed_versions == max(parsed_versions))[1]]

  # Check for SOURCE_INFO.txt in that version folder
  version_file <- file.path(sourceFolder, best_version, "SOURCE_INFO.txt")

  if (file.exists(version_file)) {
    return(version_file)
  }

  # Nothing found
  return(NA_character_)
}


# Read a file and extract all bibtex entries while handling nested braces/parentheses
extract_bib_entries_from_text <- function(text) {
  chars <- unlist(strsplit(text, "", useBytes = TRUE))
  n <- length(chars)
  i <- 1
  entries <- character(0)

  while (i <= n) {
    if (chars[i] == "@") {
      start <- i
      # find next '{' or '(' after @
      j <- i + 1
      while (j <= n && !(chars[j] %in% c("{", "("))) j <- j + 1
      if (j > n) {
        i <- i + 1
        next
      }
      open_char <- chars[j]
      close_char <- if (open_char == "{") "}" else ")"
      depth <- 1
      k <- j + 1
      # walk forward tracking depth
      while (k <= n && depth > 0) {
        if (chars[k] == open_char) {
          depth <- depth + 1
        } else if (chars[k] == close_char) depth <- depth - 1
        k <- k + 1
      }
      if (depth == 0) {
        entry <- paste(chars[start:(k - 1)], collapse = "")
        entries <- c(entries, entry)
        i <- k
        next
      } else {
        # unmatched — skip this @ and continue
        i <- j + 1
        next
      }
    } else {
      i <- i + 1
    }
  }

  entries
}

# Return the bibtex keys from a vector of bibtex entries
get_bibtex_key <- function(entry) {
  sapply(entry, function(e) {
    m <- regexpr("@[a-zA-Z]+\\{([^,]+),", e, perl = TRUE)
    if (m == -1) {
      return(NA_character_)
    }
    key <- regmatches(e, m)
    sub("@[a-zA-Z]+\\{([^,]+),", "\\1", key, perl = TRUE)
  }, USE.NAMES = FALSE)
}

# Parse fullMFA function to obtain a mapping of CalcFunction and filenames
extract_calc_output_calls <- function(func) {
  # Convert the function body to text
  func_text <- deparse(func)
  func_text <- paste(func_text, collapse = "\n")

  # Regex to match calcOutput("FunctionName", ..., file = "filename.cs4r")
  pattern <- 'calcOutput\\s*\\(\\s*"([A-Za-z0-9_]+)"[^\\)]*file\\s*=\\s*"([A-Za-z0-9_./]+)"'

  # Find matches
  matches <- gregexpr(pattern, func_text, perl = TRUE)
  captures <- regmatches(func_text, matches)[[1]]

  # Extract filenames and function names
  extract <- lapply(captures, function(x) {
    m <- regmatches(x, regexec(pattern, x, perl = TRUE))[[1]]
    data.frame(Filename = m[3], CalcFunction = paste("calc", m[2], sep = ""), stringsAsFactors = FALSE)
  })

  # Combine into one data.frame
  mapping_df <- do.call(rbind, extract)
  return(mapping_df)
}
