# h5lite_validation.R
#
# Phase 1 groundwork: compare rhdf5 vs h5lite output schemas on a real
# NEON DP4.00200.001 H5 file to finalize the .h5_ls() shim column mapping,
# verify the "//objDesc" path, and check attribute round-trip fidelity.
#
# Usage:
#   Rscript h5lite_validation.R /path/to/NEON.D19.BONA.DP4.00200.001....h5
#
# Or interactively:
#   h5file <- "/path/to/file.h5"
#   source("h5lite_validation.R")

# ---- setup ------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) {
  h5file <- args[1]
} else if (!exists("h5file")) {
  stop(
    "Provide an H5 file path either as a command-line argument or by setting\n",
    "  h5file <- '/path/to/file.h5'\n",
    "before sourcing this script.",
    call. = FALSE
  )
}

stopifnot(file.exists(h5file))
cat("Using file:", h5file, "\n\n")

has_rhdf5  <- requireNamespace("rhdf5",  quietly = TRUE)
has_h5lite <- requireNamespace("h5lite", quietly = TRUE)

if (!has_rhdf5)  cat("WARNING: rhdf5 not available\n")
if (!has_h5lite) cat("WARNING: h5lite not available\n")
if (!has_rhdf5 && !has_h5lite) stop("Neither rhdf5 nor h5lite is installed.")

sep <- function(label) cat("\n", strrep("=", 70), "\n", label, "\n",
                            strrep("=", 70), "\n", sep = "")

# ---- Section 1: h5ls column schema comparison -------------------------------
sep("SECTION 1: h5ls / h5_ls output schema comparison")

if (has_rhdf5) {
  cat("\n--- rhdf5::h5ls() output ---\n")
  rls <- rhdf5::h5ls(h5file)
  cat("class:  ", class(rls), "\n")
  cat("dim:    ", nrow(rls), "rows x", ncol(rls), "cols\n")
  cat("names:  ", paste(names(rls), collapse = ", "), "\n")
  cat("head:\n")
  print(head(rls, 10))
  cat("\notype values present:\n")
  print(table(rls$otype))
}

if (has_h5lite) {
  cat("\n--- h5lite::h5_ls() output ---\n")
  hls <- h5lite::h5_ls(h5file)
  cat("class:  ", class(hls), "\n")
  cat("dim:    ", nrow(hls), "rows x", ncol(hls), "cols\n")
  cat("names:  ", paste(names(hls), collapse = ", "), "\n")
  cat("head:\n")
  print(head(hls, 10))
  # Report all unique values of whatever column acts as the type indicator
  for (col in names(hls)) {
    vals <- unique(hls[[col]])
    if (length(vals) <= 20 && !is.numeric(hls[[col]])) {
      cat(sprintf("\nUnique values of '%s':\n", col))
      print(vals)
    }
  }
}

if (has_rhdf5 && has_h5lite) {
  cat("\n--- Row count comparison ---\n")
  cat("rhdf5::h5ls rows:  ", nrow(rls), "\n")
  cat("h5lite::h5_ls rows:", nrow(hls), "\n")

  cat("\n--- Dataset-only rows (equivalent of otype==H5I_DATASET) ---\n")
  cat("rhdf5 H5I_DATASET count:", sum(rls$otype == "H5I_DATASET"), "\n")

  # Try to identify the h5lite equivalent column/value
  for (col in names(hls)) {
    vals <- unique(hls[[col]])
    if (length(vals) <= 10 && any(grepl("dataset|DATASET|data", vals, ignore.case = TRUE))) {
      cat(sprintf("h5lite column '%s' has dataset-like values: %s\n",
                  col, paste(vals, collapse = ", ")))
    }
  }
}

# ---- Section 2: path used by downstream code --------------------------------
sep("SECTION 2: How downstream code constructs paths from h5ls output")

if (has_rhdf5) {
  cat("\n--- rhdf5 path construction (paste(group, name, sep='/')) ---\n")
  rls_ds <- rls[rls$otype == "H5I_DATASET", ]
  example_paths <- paste(rls_ds$group, rls_ds$name, sep = "/")
  cat("First 5 constructed paths:\n")
  print(head(example_paths, 5))

  cat("\ndirname of group column (first 5):\n")
  print(head(dirname(sub("^/", "", rls_ds$group)), 5))
  cat("basename of group column (first 5):\n")
  print(head(basename(sub("^/", "", rls_ds$group)), 5))
}

if (has_h5lite) {
  cat("\n--- h5lite raw path/name column values ---\n")
  hls_ds <- if (any(grepl("dataset|DATASET", unlist(hls), ignore.case = TRUE))) {
    # filter to datasets if a type column exists
    type_col <- names(hls)[sapply(names(hls), function(cn) {
      any(grepl("dataset|DATASET", hls[[cn]], ignore.case = TRUE))
    })]
    if (length(type_col) > 0) hls[grepl("dataset|DATASET", hls[[type_col[1]]], ignore.case = TRUE), ]
    else hls
  } else hls
  cat("First 10 rows of dataset-filtered h5lite output:\n")
  print(head(hls_ds, 10))
}

# ---- Section 3: //objDesc path test -----------------------------------------
sep("SECTION 3: '//objDesc' double-slash path test")

if (has_rhdf5) {
  cat("\n--- rhdf5::h5read(file, '//objDesc') ---\n")
  result_rhdf5 <- base::try(rhdf5::h5read(h5file, name = "//objDesc"), silent = TRUE)
  if (inherits(result_rhdf5, "try-error")) {
    cat("FAILED with //objDesc\n")
    cat(conditionMessage(attr(result_rhdf5, "condition")), "\n")
    cat("Trying '/objDesc'...\n")
    result_rhdf5 <- base::try(rhdf5::h5read(h5file, name = "/objDesc"), silent = TRUE)
    if (inherits(result_rhdf5, "try-error")) cat("FAILED with /objDesc too\n")
    else cat("SUCCESS with /objDesc\n")
  } else {
    cat("SUCCESS with //objDesc\n")
    cat("class:", class(result_rhdf5), " dim:", paste(dim(result_rhdf5), collapse="x"),
        " names:", paste(names(result_rhdf5), collapse=", "), "\n")
  }
}

if (has_h5lite) {
  cat("\n--- h5lite::h5_read(file, '//objDesc') ---\n")
  result_h5lite_dbl <- base::try(h5lite::h5_read(h5file, "//objDesc"), silent = TRUE)
  if (inherits(result_h5lite_dbl, "try-error")) {
    cat("FAILED with //objDesc\n")
    cat(conditionMessage(attr(result_h5lite_dbl, "condition")), "\n")
    cat("Trying '/objDesc'...\n")
    result_h5lite_sg <- base::try(h5lite::h5_read(h5file, "/objDesc"), silent = TRUE)
    if (inherits(result_h5lite_sg, "try-error")) {
      cat("FAILED with /objDesc too\n")
      cat(conditionMessage(attr(result_h5lite_sg, "condition")), "\n")
      cat("CONCLUSION: path normalization required in .h5_read() shim\n")
    } else {
      cat("SUCCESS with /objDesc\n")
      cat("CONCLUSION: strip leading double-slash in .h5_read() shim\n")
    }
  } else {
    cat("SUCCESS with //objDesc — no path normalization needed\n")
  }
}

# ---- Section 4: attribute round-trip ----------------------------------------
sep("SECTION 4: Attribute round-trip fidelity")

# Use listObj$group[2] as the target path (what footRaster does for locAttr)
if (has_rhdf5) {
  rls_all <- rhdf5::h5ls(h5file)
  # pick a path known to have attributes: the site group (second element typically)
  attr_path <- rls_all$group[2]
  if (nchar(attr_path) == 0 || attr_path == "/") attr_path <- rls_all$group[min(which(nchar(rls_all$group) > 1))]

  cat(sprintf("\nUsing path for attribute test: '%s'\n", attr_path))

  cat("\n--- rhdf5::h5readAttributes() ---\n")
  rattrs <- base::try(rhdf5::h5readAttributes(h5file, name = attr_path), silent = TRUE)
  if (inherits(rattrs, "try-error")) {
    cat("FAILED:", conditionMessage(attr(rattrs, "condition")), "\n")
  } else {
    cat("Attribute names:", paste(names(rattrs), collapse = ", "), "\n")
    cat("Attribute classes:", paste(sapply(rattrs, class), collapse = ", "), "\n")
    cat("Attribute lengths:", paste(sapply(rattrs, length), collapse = ", "), "\n")
    if (length(rattrs) > 0) {
      cat("First attribute value:\n")
      print(rattrs[[1]])
    }
  }

  if (has_h5lite) {
    cat("\n--- h5lite attribute read (h5_attr_names + h5_read loop) ---\n")
    anames <- base::try(h5lite::h5_attr_names(h5file, attr_path), silent = TRUE)
    if (inherits(anames, "try-error")) {
      cat("h5_attr_names FAILED:", conditionMessage(attr(anames, "condition")), "\n")
      # Try alternative API forms
      cat("Trying h5lite::h5_read(file, path, attr='<name>') form...\n")
      # Can't iterate if we don't have names; report API issue
      cat("ACTION NEEDED: determine correct h5lite attribute-name listing function\n")
    } else {
      cat("Attribute names (h5lite):", paste(anames, collapse = ", "), "\n")
      if (!inherits(rattrs, "try-error")) {
        missing_in_h5lite <- setdiff(names(rattrs), anames)
        extra_in_h5lite   <- setdiff(anames, names(rattrs))
        if (length(missing_in_h5lite) > 0)
          cat("WARN: attributes in rhdf5 but missing in h5lite:", paste(missing_in_h5lite, collapse=", "), "\n")
        if (length(extra_in_h5lite) > 0)
          cat("WARN: attributes in h5lite but missing in rhdf5:", paste(extra_in_h5lite, collapse=", "), "\n")
        if (length(missing_in_h5lite) == 0 && length(extra_in_h5lite) == 0)
          cat("OK: attribute name sets match\n")
      }

      cat("\n--- Reading each attribute value via h5lite ---\n")
      lattrs <- lapply(anames, function(a) {
        base::try(h5lite::h5_read(h5file, attr_path, attr = a), silent = TRUE)
      })
      names(lattrs) <- anames

      read_errors <- sapply(lattrs, inherits, "try-error")
      if (any(read_errors)) {
        cat("FAILED to read attributes:", paste(anames[read_errors], collapse=", "), "\n")
        cat("ACTION NEEDED: verify h5lite attribute read API\n")
      } else {
        cat("Attribute classes:", paste(sapply(lattrs, class), collapse = ", "), "\n")
        cat("Attribute lengths:", paste(sapply(lattrs, length), collapse = ", "), "\n")
      }

      # Compare values for overlapping names
      if (!inherits(rattrs, "try-error")) {
        common <- intersect(names(rattrs), anames)
        cat(sprintf("\n--- Value comparison for %d common attributes ---\n", length(common)))
        for (nm in common) {
          rv <- rattrs[[nm]]
          lv <- lattrs[[nm]]
          if (!inherits(lv, "try-error")) {
            eq <- isTRUE(all.equal(rv, lv))
            cat(sprintf("  %-30s  %s\n", nm, if (eq) "MATCH" else "MISMATCH"))
            if (!eq) {
              cat("    rhdf5 : "); print(rv)
              cat("    h5lite: "); print(lv)
            }
          }
        }
      }
    }
  }
}

# ---- Section 5: h5read data round-trip --------------------------------------
sep("SECTION 5: h5_read data round-trip on a dataset")

if (has_rhdf5 && has_h5lite) {
  # pick the first H5I_DATASET path
  rls_ds2 <- rls[rls$otype == "H5I_DATASET", ]
  test_ds_path <- paste(rls_ds2$group[1], rls_ds2$name[1], sep = "/")
  # normalize leading double-slash
  test_ds_path <- gsub("^//", "/", test_ds_path)
  cat(sprintf("\nUsing dataset path: '%s'\n", test_ds_path))

  cat("\n--- rhdf5::h5read ---\n")
  rdata <- base::try(rhdf5::h5read(h5file, test_ds_path), silent = TRUE)
  if (inherits(rdata, "try-error")) {
    cat("FAILED:", conditionMessage(attr(rdata, "condition")), "\n")
  } else {
    cat("class:", class(rdata), " dim:", paste(dim(rdata), collapse="x"),
        " length:", length(rdata), "\n")
  }

  cat("\n--- h5lite::h5_read ---\n")
  ldata <- base::try(h5lite::h5_read(h5file, test_ds_path), silent = TRUE)
  if (inherits(ldata, "try-error")) {
    cat("FAILED:", conditionMessage(attr(ldata, "condition")), "\n")
  } else {
    cat("class:", class(ldata), " dim:", paste(dim(ldata), collapse="x"),
        " length:", length(ldata), "\n")
  }

  if (!inherits(rdata, "try-error") && !inherits(ldata, "try-error")) {
    eq <- isTRUE(all.equal(rdata, ldata, check.attributes = FALSE))
    cat("\nData values equal (all.equal, ignoring attributes):", eq, "\n")
    if (!eq) cat("WARN: data values differ between backends\n")
  }
}

# ---- Section 6: h5lite persistent handle API --------------------------------
sep("SECTION 6: h5lite persistent handle API (for batch read optimization)")

if (has_h5lite) {
  cat("\nChecking h5lite::h5_open() existence and handle methods...\n")
  has_h5_open <- existsFunction <- exists("h5_open", envir = asNamespace("h5lite"), inherits = FALSE)
  cat("h5lite::h5_open exists:", has_h5_open, "\n")

  if (has_h5_open) {
    h <- base::try(h5lite::h5_open(h5file), silent = TRUE)
    if (inherits(h, "try-error")) {
      cat("h5_open FAILED:", conditionMessage(attr(h, "condition")), "\n")
    } else {
      cat("h5_open returned object of class:", class(h), "\n")
      cat("Methods/names on handle:", paste(names(h), collapse = ", "), "\n")
      # Try close
      close_fn <- if ("close" %in% names(h)) h$close else NULL
      if (!is.null(close_fn)) {
        close_fn()
        cat("h$close() succeeded\n")
      } else {
        cat("No $close() method found on handle — check h5lite API\n")
      }
    }
  } else {
    cat("h5_open not found — persistent handle optimization not available in this h5lite version\n")
    cat("Batch reads will fall back to per-call h5_read()\n")
  }
}

# ---- Summary ----------------------------------------------------------------
sep("SUMMARY — Action items for h5_backend.R shim")

cat("
Complete this table with observed values above, then use it to finalize
the .h5_ls() shim in h5_backend.R:

  h5lite column for parent path  : [fill from Section 1]
  h5lite column for leaf name    : [fill from Section 1]
  h5lite column for object type  : [fill from Section 1]
  h5lite 'dataset' type value    : [fill from Section 1]
  h5lite 'group' type value      : [fill from Section 1]
  //objDesc normalization needed : [YES/NO from Section 3]
  Attribute API function name    : [h5_attr_names or other — Section 4]
  Attribute read API             : [h5_read(file, path, attr=name) — Section 4]
  Persistent handle available    : [YES/NO from Section 6]
  Data values match between backends: [YES/NO from Section 5]
")
