`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

pipeline_stop <- function(...) {
  stop(paste0(...), call. = FALSE)
}

make_dir <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

project_path <- function(root, path) {
  if (is.null(path)) return(NULL)
  normalizePath(
    file.path(root, path),
    winslash = "/",
    mustWork = FALSE
  )
}

path_for_manifest <- function(path, root = getwd()) {
  normalized_path <- normalizePath(
    path,
    winslash = "/",
    mustWork = FALSE
  )
  normalized_root <- normalizePath(
    root,
    winslash = "/",
    mustWork = TRUE
  )
  prefix <- paste0(tolower(normalized_root), "/")
  if (startsWith(tolower(normalized_path), prefix)) {
    return(substr(normalized_path, nchar(normalized_root) + 2L, nchar(normalized_path)))
  }
  normalized_path
}

sha256_path <- function(path) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    pipeline_stop("Package 'digest' is required for provenance hashing.")
  }
  if (file.exists(path) && !dir.exists(path)) {
    return(digest::digest(
      file = path,
      algo = "sha256",
      serialize = FALSE
    ))
  }
  if (dir.exists(path)) {
    files <- sort(list.files(
      path,
      recursive = TRUE,
      full.names = TRUE,
      all.files = TRUE,
      no.. = TRUE
    ))
    records <- if (length(files) == 0L) {
      "EMPTY_DIRECTORY"
    } else {
      paste(
        vapply(files, path_for_manifest, character(1), root = path),
        file.info(files)$size,
        vapply(files, function(file) {
          digest::digest(
            file = file,
            algo = "sha256",
            serialize = FALSE
          )
        }, character(1)),
        sep = "|"
      )
    }
    return(digest::digest(
      paste(records, collapse = "\n"),
      algo = "sha256",
      serialize = FALSE
    ))
  }
  NA_character_
}

audit_paths <- function(records, root = getwd()) {
  paths <- as.character(records$path)
  is_directory <- vapply(paths, dir.exists, logical(1))
  sizes <- vapply(paths, function(path) {
    if (dir.exists(path)) {
      files <- list.files(
        path,
        recursive = TRUE,
        full.names = TRUE,
        all.files = TRUE,
        no.. = TRUE
      )
      return(sum(file.info(files)$size, na.rm = TRUE))
    }
    if (file.exists(path)) return(file.info(path)$size)
    NA_real_
  }, numeric(1))
  records |>
    dplyr::mutate(
      path = vapply(paths, path_for_manifest, character(1), root = root),
      object_type = ifelse(is_directory, "directory", "file"),
      size_bytes = sizes,
      sha256 = vapply(paths, sha256_path, character(1))
    )
}

clean_text <- function(x) {
  y <- trimws(as.character(x))
  y[y %in% c("", "NA", "N/A", "NULL")] <- NA_character_
  y
}

safe_numeric <- function(x) {
  y <- clean_text(x)
  suppressWarnings(as.numeric(gsub(",", "", y, fixed = TRUE)))
}

safe_token <- function(x) {
  y <- gsub("[^A-Za-z0-9._-]+", "_", as.character(x))
  y <- gsub("_+", "_", y)
  y <- sub("^_+", "", y)
  y <- sub("_+$", "", y)
  ifelse(nzchar(y), y, "item")
}

write_csv_safe <- function(data, path) {
  make_dir(dirname(path))
  if (is.null(data) || ncol(data) == 0L) {
    data <- tibble::tibble(status = "No records generated")
  }
  readr::write_csv(as.data.frame(data), path, na = "")
  invisible(path)
}

read_csv_input <- function(path, required_column = NULL) {
  if (!file.exists(path)) {
    pipeline_stop("Missing input file: ", path)
  }
  skip <- 0L
  if (!is.null(required_column)) {
    lines <- readr::read_lines(
      path,
      n_max = 30L,
      locale = readr::locale(encoding = "UTF-8")
    )
    header_hits <- which(vapply(lines, function(line) {
      fields <- strsplit(line, ",", fixed = TRUE)[[1]]
      required_column %in% gsub('^"|"$', "", trimws(fields))
    }, logical(1)))
    if (length(header_hits) == 0L) {
      pipeline_stop(
        "Could not find header column '",
        required_column,
        "' in ",
        path
      )
    }
    skip <- header_hits[[1]] - 1L
  }
  readr::read_csv(
    path,
    skip = skip,
    locale = readr::locale(encoding = "UTF-8"),
    show_col_types = FALSE,
    progress = FALSE,
    name_repair = "unique"
  )
}

parse_flexible_date <- function(x) {
  y <- clean_text(x)
  y <- sub("\\s+[0-9]{1,2}:[0-9]{2}.*$", "", y)
  out <- as.Date(rep(NA_character_, length(y)))
  for (fmt in c("%d-%m-%Y", "%d/%m/%Y", "%Y/%m/%d", "%Y-%m-%d")) {
    missing <- is.na(out) & !is.na(y)
    if (!any(missing)) break
    out[missing] <- as.Date(y[missing], format = fmt)
  }
  out
}

derive_age_years <- function(age_raw, created_raw) {
  numeric_age <- safe_numeric(age_raw)
  plausible <- !is.na(numeric_age) & numeric_age >= 0 & numeric_age <= 20
  birth <- parse_flexible_date(age_raw)
  created <- parse_flexible_date(created_raw)
  from_dates <- as.numeric(created - birth) / 365.25
  result <- ifelse(plausible, numeric_age, from_dates)
  result[!is.finite(result) | result < 0 | result > 20] <- NA_real_
  round(result, 3)
}

normalize_sex <- function(x) {
  y <- tolower(clean_text(x))
  dplyr::case_when(
    y %in% c("m", "male") ~ "Male",
    y %in% c("f", "female") ~ "Female",
    is.na(y) ~ NA_character_,
    TRUE ~ stringr::str_to_title(y)
  )
}

normalize_neuter <- function(x) {
  y <- tolower(clean_text(x))
  dplyr::case_when(
    y %in% c("yes", "true", "1") ~ "neutered_or_spayed",
    y %in% c("no", "false", "0") ~ "intact",
    TRUE ~ NA_character_
  )
}

derive_diet_broad <- function(x) {
  y <- tolower(clean_text(x))
  dplyr::case_when(
    is.na(y) ~ NA_character_,
    stringr::str_detect(y, "mixed|wet.*dry|dry.*wet") ~ "Mixed",
    stringr::str_detect(y, "raw") ~ "Raw",
    stringr::str_detect(y, "kibble|dry") ~ "Dry",
    stringr::str_detect(y, "wet|tinned|canned") ~ "Wet",
    stringr::str_detect(y, "home|fresh|cooked") ~ "Home-prepared/fresh",
    TRUE ~ "Other"
  )
}

derive_stool_flag <- function(x) {
  score <- suppressWarnings(
    as.integer(stringr::str_extract(as.character(x), "(?<!\\d)[1-7](?!\\d)"))
  )
  dplyr::case_when(
    score %in% c(1L, 7L) ~ "yes",
    score %in% 2:6 ~ "no",
    TRUE ~ "unknown"
  )
}

keyword_flag <- function(x, pattern) {
  y <- tolower(clean_text(x))
  ifelse(
    !is.na(y) & stringr::str_detect(y, pattern),
    "yes",
    "no"
  )
}

column_or_na <- function(tbl, column) {
  if (column %in% names(tbl)) tbl[[column]] else rep(NA_character_, nrow(tbl))
}

derive_metadata2 <- function(tbl, source_set) {
  required <- c("Serial Number", "Created", "Sex", "Age")
  missing <- setdiff(required, names(tbl))
  if (length(missing) > 0L) {
    pipeline_stop(
      "metadata2 in ", source_set, " is missing: ",
      paste(missing, collapse = ", ")
    )
  }
  supplements <- column_or_na(tbl, "Supplements")
  medication <- column_or_na(tbl, "Medication")
  antibiotics <- tolower(clean_text(column_or_na(tbl, "Antibiotics")))
  probiotic_pattern <- paste(
    c(
      "probiotic", "synbiotic", "prebiotic", "postbiotic",
      "\\bfos\\b", "\\bmos\\b", "inulin", "fibre", "fiber",
      "lactobacillus", "bifidobacterium", "enterococcus\\s+faecium"
    ),
    collapse = "|"
  )
  antibiotic_pattern <- paste(
    c(
      "antibiotic", "amoxicillin", "amoxycillin", "metronidazole",
      "clindamycin", "cephalexin", "doxycycline", "enrofloxacin",
      "marbofloxacin", "trimethoprim"
    ),
    collapse = "|"
  )
  antiepileptic_pattern <- paste(
    c(
      "epilep", "seizure", "phenobarb", "imepitoin", "pexion",
      "levetiracetam", "keppra", "potassium bromide", "gabapentin",
      "zonisamide"
    ),
    collapse = "|"
  )
  gi_pattern <- paste(
    c(
      "gastro", "\\bgi\\b", "omeprazole", "famotidine", "antacid",
      "prokinetic", "maropitant", "cerenia", "ondansetron",
      "loperamide", "stool softener"
    ),
    collapse = "|"
  )
  recent_antibiotic <- !is.na(antibiotics) &
    stringr::str_detect(
      antibiotics,
      "within\\s*1\\s*-\\s*3\\s*months|within\\s*3\\s*-\\s*6\\s*months"
    )
  medication_antibiotic <- keyword_flag(
    medication,
    antibiotic_pattern
  ) == "yes"

  tibble::as_tibble(tbl) |>
    dplyr::mutate(
      sample_id = clean_text(.data[["Serial Number"]]),
      source_set = source_set,
      age_years = derive_age_years(
        .data[["Age"]],
        .data[["Created"]]
      ),
      sex_normalized = normalize_sex(.data[["Sex"]]),
      neuter_status = normalize_neuter(
        column_or_na(tbl, "Neutered")
      ),
      diet_broad = derive_diet_broad(
        column_or_na(tbl, "Diet")
      ),
      body_shape_numeric = safe_numeric(
        column_or_na(tbl, "Body Shape")
      ),
      activity = clean_text(
        column_or_na(tbl, "Activity")
      ),
      setting = clean_text(
        column_or_na(tbl, "Setting")
      ),
      abnormal_stool_flag = derive_stool_flag(
        column_or_na(tbl, "Stool")
      ),
      antibiotics_flag = ifelse(
        recent_antibiotic | medication_antibiotic,
        "yes",
        "no"
      ),
      probiotic_related_flag = keyword_flag(
        supplements,
        probiotic_pattern
      ),
      GI_medication_flag = keyword_flag(
        medication,
        gi_pattern
      ),
      antiepileptic_medication_flag = keyword_flag(
        medication,
        antiepileptic_pattern
      )
    )
}

find_manifest_column <- function(tbl, candidates, regex, label) {
  exact <- intersect(candidates, names(tbl))
  if (length(exact) > 0L) return(exact[[1]])
  hits <- names(tbl)[grepl(regex, names(tbl), ignore.case = TRUE)]
  if (length(hits) == 0L) {
    pipeline_stop(
      "Could not find ", label, " in taxonomy manifest. Columns: ",
      paste(names(tbl), collapse = "; ")
    )
  }
  hits[[1]]
}

read_taxonomy_file <- function(source, file_name) {
  if (identical(source$type, "directory")) {
    files <- list.files(
      source$path,
      pattern = "\\.biome9\\.csv$",
      full.names = TRUE,
      recursive = TRUE,
      ignore.case = TRUE
    )
    hit <- files[basename(files) == basename(file_name)]
    if (length(hit) != 1L) {
      pipeline_stop(
        "Expected one taxonomy file named ", file_name,
        "; found ", length(hit), " in ", source$path
      )
    }
    return(read_csv_input(hit[[1]]))
  }
  if (identical(source$type, "zip")) {
    entries <- utils::unzip(source$path, list = TRUE)$Name
    hit <- entries[basename(entries) == basename(file_name)]
    if (length(hit) != 1L) {
      pipeline_stop(
        "Expected one taxonomy entry named ", file_name,
        "; found ", length(hit), " in ", source$path
      )
    }
    connection <- unz(source$path, hit[[1]], open = "rb")
    on.exit(close(connection), add = TRUE)
    return(readr::read_csv(
      connection,
      locale = readr::locale(encoding = "UTF-8"),
      show_col_types = FALSE,
      progress = FALSE,
      name_repair = "minimal"
    ))
  }
  pipeline_stop("Unsupported taxonomy source type: ", source$type)
}

taxonomy_sample_to_long <- function(
    sample_id,
    taxonomy_file,
    source,
    source_set) {
  raw <- read_taxonomy_file(source, taxonomy_file)
  required <- c("total", "phylum", "genus")
  missing <- setdiff(required, names(raw))
  if (length(missing) > 0L) {
    pipeline_stop(
      taxonomy_file, " is missing taxonomy columns: ",
      paste(missing, collapse = ", ")
    )
  }
  counts <- safe_numeric(raw$total)
  purrr::map_dfr(c("phylum", "genus"), function(rank) {
    taxon <- clean_text(raw[[rank]])
    taxon[is.na(taxon)] <- "Unclassified"
    tibble::tibble(taxon = taxon, count = counts) |>
      dplyr::filter(is.finite(.data$count), .data$count > 0) |>
      dplyr::group_by(.data$taxon) |>
      dplyr::summarise(count = sum(.data$count), .groups = "drop") |>
      dplyr::mutate(
        sample_id = sample_id,
        source_set = source_set,
        rank = rank,
        .before = 1
      )
  })
}

load_source_set <- function(name, definition, project_root) {
  metadata1_path <- project_path(project_root, definition$metadata1)
  metadata2_path <- project_path(project_root, definition$metadata2)
  metadata1 <- read_csv_input(
    metadata1_path,
    "Sample ID"
  ) |>
    # Report exports are combined across files and later classified/parsed
    # explicitly. Reading every raw report field as text prevents harmless
    # Excel/CSV inference differences (for example Date versus character)
    # from blocking an extension analysis.
    dplyr::mutate(
      dplyr::across(
        dplyr::everything(),
        ~ clean_text(.x)
      )
    ) |>
    dplyr::mutate(
      sample_id = clean_text(.data[["Sample ID"]]),
      source_set = name
    )
  metadata2 <- derive_metadata2(
    read_csv_input(metadata2_path, "Serial Number"),
    name
  )
  if (anyDuplicated(metadata1$sample_id) ||
      anyDuplicated(metadata2$sample_id) ||
      any(is.na(metadata1$sample_id)) ||
      any(is.na(metadata2$sample_id))) {
    pipeline_stop("Duplicate or missing sample ID in source set ", name)
  }
  if (!setequal(metadata1$sample_id, metadata2$sample_id)) {
    pipeline_stop("metadata1/metadata2 IDs differ in source set ", name)
  }

  taxonomy_long <- tibble::tibble()
  taxonomy_manifest <- tibble::tibble()
  if (!is.null(definition$taxonomy)) {
    manifest_path <- project_path(
      project_root,
      definition$taxonomy_manifest
    )
    taxonomy_manifest <- read_csv_input(
      manifest_path,
      "sampleID"
    )
    id_column <- find_manifest_column(
      taxonomy_manifest,
      c("sampleID", "Sample ID", "Serial Number"),
      "sample.*id|serial",
      "sample ID"
    )
    file_column <- find_manifest_column(
      taxonomy_manifest,
      c("\u6587\u4ef6\u540d\u79f0", "file_name", "filename"),
      "\u6587\u4ef6|file",
      "taxonomy file name"
    )
    batch_column <- find_manifest_column(
      taxonomy_manifest,
      c("\u6240\u5728batch", "batch"),
      "batch",
      "batch"
    )
    taxonomy_manifest <- taxonomy_manifest |>
      dplyr::transmute(
        sample_id = clean_text(.data[[id_column]]),
        taxonomy_file = clean_text(.data[[file_column]]),
        batch = clean_text(.data[[batch_column]]),
        source_set = name
      )
    if (!setequal(metadata1$sample_id, taxonomy_manifest$sample_id)) {
      pipeline_stop(
        "Report/taxonomy IDs differ in source set ", name
      )
    }
    source <- list(
      type = definition$taxonomy$type,
      path = project_path(project_root, definition$taxonomy$path)
    )
    if (!file.exists(source$path) && !dir.exists(source$path)) {
      pipeline_stop("Missing taxonomy source: ", source$path)
    }
    taxonomy_long <- purrr::pmap_dfr(
      taxonomy_manifest,
      function(sample_id, taxonomy_file, batch, source_set) {
        taxonomy_sample_to_long(
          sample_id,
          taxonomy_file,
          source,
          source_set
        )
      }
    )
    if (dplyr::n_distinct(taxonomy_long$sample_id) !=
        nrow(taxonomy_manifest)) {
      pipeline_stop("Taxonomy reading was incomplete for ", name)
    }
  }

  list(
    name = name,
    metadata1 = metadata1,
    metadata2 = metadata2,
    taxonomy_manifest = taxonomy_manifest,
    taxonomy_long = taxonomy_long,
    has_taxonomy = !is.null(definition$taxonomy),
    input_paths = tibble::tibble(
      source_set = name,
      input_type = c(
        "metadata1",
        "metadata2",
        if (!is.null(definition$taxonomy)) {
          c("taxonomy_manifest", "taxonomy_source")
        } else {
          character()
        }
      ),
      path = c(
        metadata1_path,
        metadata2_path,
        if (!is.null(definition$taxonomy)) {
          c(
            project_path(project_root, definition$taxonomy_manifest),
            project_path(project_root, definition$taxonomy$path)
          )
        } else {
          character()
        }
      )
    )
  )
}

classify_report_metrics <- function(
    report,
    metric_start,
    numeric_fraction,
    minimum_n) {
  start_index <- match(metric_start, names(report))
  if (is.na(start_index)) {
    pipeline_stop("Report metric start column not found: ", metric_start)
  }
  excluded <- c(
    "sample_id", "source_set", "group_role", "group_label"
  )
  metrics <- setdiff(
    names(report)[seq.int(start_index, ncol(report))],
    excluded
  )
  registry <- purrr::map_dfr(metrics, function(metric) {
    raw <- clean_text(report[[metric]])
    numeric <- safe_numeric(raw)
    raw_n <- sum(!is.na(raw))
    numeric_n <- sum(!is.na(numeric))
    parse_fraction <- ifelse(raw_n > 0, numeric_n / raw_n, 0)
    unique_numeric_n <- dplyr::n_distinct(
      numeric[!is.na(numeric)]
    )
    tibble::tibble(
      metric = metric,
      nonmissing_raw_n = raw_n,
      numeric_n = numeric_n,
      numeric_parse_fraction = parse_fraction,
      unique_numeric_n = unique_numeric_n,
      zero_fraction = ifelse(
        numeric_n > 0,
        mean(numeric[!is.na(numeric)] == 0),
        NA_real_
      ),
      metric_type = ifelse(
        parse_fraction >= numeric_fraction &&
          numeric_n >= minimum_n,
        "numeric",
        "categorical"
      ),
      model_eligible = parse_fraction >= numeric_fraction &&
        numeric_n >= minimum_n &&
        unique_numeric_n >= 2L
    )
  })
  numeric_metrics <- registry$metric[
    registry$metric_type == "numeric"
  ]
  numeric_matrix <- report |>
    dplyr::select(
      "sample_id",
      "source_set",
      "group_role",
      "group_label",
      dplyr::all_of(numeric_metrics)
    )
  for (metric in numeric_metrics) {
    numeric_matrix[[metric]] <- safe_numeric(numeric_matrix[[metric]])
  }
  list(
    registry = registry,
    numeric_matrix = numeric_matrix,
    raw = report
  )
}

build_taxonomy_matrix <- function(
    taxonomy_long,
    rank,
    sample_order) {
  wide <- taxonomy_long |>
    dplyr::filter(.data$rank == .env$rank) |>
    dplyr::select("sample_id", "taxon", "count") |>
    tidyr::pivot_wider(
      names_from = "taxon",
      values_from = "count",
      values_fill = 0
    )
  tibble::tibble(sample_id = sample_order) |>
    dplyr::left_join(wide, by = "sample_id") |>
    dplyr::mutate(
      dplyr::across(
        -dplyr::all_of("sample_id"),
        ~ dplyr::coalesce(.x, 0)
      )
    )
}

matrix_to_relative <- function(counts) {
  values <- as.matrix(counts[, -1, drop = FALSE])
  storage.mode(values) <- "double"
  totals <- rowSums(values)
  relative <- values / ifelse(totals > 0, totals, 1)
  tibble::as_tibble(relative, .name_repair = "minimal") |>
    dplyr::mutate(sample_id = counts$sample_id, .before = 1)
}

assemble_analysis_data <- function(
    analysis_id,
    definition,
    source_data,
    config) {
  bind_role <- function(set_names, role, label, component) {
    dplyr::bind_rows(lapply(set_names, function(set_name) {
      value <- source_data[[set_name]][[component]]
      if (is.null(value) || nrow(value) == 0L) return(NULL)
      # metadata2 contains many export-only fields whose inferred classes can
      # differ between workbooks (for example Sample Date as text versus Date).
      # The thesis analyses only need the harmonised variables below, so keep
      # that explicit project-specific interface before combining source sets.
      if (identical(component, "metadata2")) {
        value <- value |>
          dplyr::select(
            dplyr::any_of(c(
              "sample_id",
              "source_set",
              "age_years",
              "sex_normalized",
              "neuter_status",
              "diet_broad",
              "body_shape_numeric",
              "activity",
              "setting",
              "abnormal_stool_flag",
              "antibiotics_flag",
              "probiotic_related_flag",
              "GI_medication_flag",
              "antiepileptic_medication_flag"
            ))
          )
      }
      value |>
        dplyr::mutate(
          group_role = role,
          group_label = label
        )
    }))
  }
  group_1_metadata2 <- bind_role(
    definition$group_1_sets,
    "group_1",
    definition$group_1_label,
    "metadata2"
  )
  group_2_metadata2 <- bind_role(
    definition$group_2_sets,
    "group_2",
    definition$group_2_label,
    "metadata2"
  )
  metadata2 <- dplyr::bind_rows(
    group_1_metadata2,
    group_2_metadata2
  )
  if (anyDuplicated(metadata2$sample_id)) {
    duplicated_ids <- unique(
      metadata2$sample_id[duplicated(metadata2$sample_id)]
    )
    pipeline_stop(
      analysis_id,
      " has overlapping or duplicated samples: ",
      paste(duplicated_ids, collapse = ";")
    )
  }

  report <- dplyr::bind_rows(
    bind_role(
      definition$group_1_sets,
      "group_1",
      definition$group_1_label,
      "metadata1"
    ),
    bind_role(
      definition$group_2_sets,
      "group_2",
      definition$group_2_label,
      "metadata1"
    )
  )
  if (!setequal(report$sample_id, metadata2$sample_id)) {
    pipeline_stop(
      analysis_id,
      " has different report and metadata2 sample IDs"
    )
  }
  report_info <- classify_report_metrics(
    report,
    config$report_metric_start,
    config$methods$report_numeric_parse_fraction,
    config$methods$report_minimum_nonmissing_n
  )

  taxonomy_counts <- list()
  taxonomy_relative <- list()
  taxonomy_ids <- character()
  if (isTRUE(definition$run_taxonomy)) {
    taxonomy_long <- dplyr::bind_rows(
      bind_role(
        definition$group_1_sets,
        "group_1",
        definition$group_1_label,
        "taxonomy_long"
      ),
      bind_role(
        definition$group_2_sets,
        "group_2",
        definition$group_2_label,
        "taxonomy_long"
      )
    )
    taxonomy_ids_from_data <- unique(taxonomy_long$sample_id)
    if (!setequal(taxonomy_ids_from_data, metadata2$sample_id)) {
      pipeline_stop(
        analysis_id,
        " is configured for taxonomy but not every sample has taxonomy"
      )
    }
    # Keep a deterministic taxonomy order: each source taxonomy manifest
    # supplies its sample order, while broader analyses may explicitly place
    # extension sets after the complete strict base. This order does not
    # change the sample set or distance statistics, but it ensures that
    # repeated runs reproduce the seeded permutation P values.
    taxonomy_set_order <- definition$taxonomy_set_order %||%
      c(definition$group_1_sets, definition$group_2_sets)
    taxonomy_ids <- unlist(
      lapply(taxonomy_set_order, function(set_name) {
        manifest <- source_data[[set_name]]$taxonomy_manifest
        if (is.null(manifest) || nrow(manifest) == 0L) {
          pipeline_stop(
            analysis_id,
            " taxonomy_set_order includes a set without taxonomy: ",
            set_name
          )
        }
        manifest$sample_id
      }),
      use.names = FALSE
    )
    if (anyDuplicated(taxonomy_ids) ||
        !setequal(taxonomy_ids, taxonomy_ids_from_data)) {
      pipeline_stop(
        analysis_id,
        " taxonomy manifest order is duplicated or incomplete"
      )
    }
    taxonomy_counts <- list(
      phylum = build_taxonomy_matrix(
        taxonomy_long,
        "phylum",
        taxonomy_ids
      ),
      genus = build_taxonomy_matrix(
        taxonomy_long,
        "genus",
        taxonomy_ids
      )
    )
    taxonomy_relative <- purrr::map(
      taxonomy_counts,
      matrix_to_relative
    )
  }

  sample_audit <- metadata2 |>
    dplyr::transmute(
      analysis_id = analysis_id,
      sample_id,
      source_set,
      group_role,
      group_label,
      report_available = sample_id %in% report$sample_id,
      taxonomy_available = sample_id %in% taxonomy_ids,
      included_in_report = isTRUE(definition$run_report),
      included_in_taxonomy = isTRUE(definition$run_taxonomy) &
        sample_id %in% taxonomy_ids
    )

  list(
    analysis_id = analysis_id,
    definition = definition,
    metadata2 = metadata2,
    report_raw = report,
    report_registry = report_info$registry,
    report_matrix = report_info$numeric_matrix,
    taxonomy_counts = taxonomy_counts,
    taxonomy_relative = taxonomy_relative,
    sample_audit = sample_audit
  )
}
