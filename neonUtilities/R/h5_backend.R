##############################################################################################
# h5_backend.R
#
# Internal HDF5 backend-dispatch helpers. These thin wrappers call either
# rhdf5 (Bioconductor) or h5lite (CRAN) depending on which is installed,
# preferring rhdf5 when both are present. All public-facing functions that
# need HDF5 I/O should call these helpers rather than rhdf5:: directly.
#
# Public API surface covered:
#   .h5_backend()          – return the active backend name ("rhdf5" or "h5lite")
#   .h5_ls(file)           – list HDF5 objects; returns data.frame with columns
#                            group, name, otype (values "H5I_DATASET"/"H5I_GROUP")
#   .h5_read(file, name)   – read a dataset or group; optionally attach HDF5
#                            attributes as R attributes (read.attributes=TRUE)
#   .h5_read_attributes(file, name) – read HDF5 attributes as a named list

##############################################################################################

# ---- backend selector -------------------------------------------------------

.h5_backend <- function() {
  has_rhdf5  <- requireNamespace("rhdf5",  quietly = TRUE)
  has_h5lite <- requireNamespace("h5lite", quietly = TRUE)
  if (!has_rhdf5 && !has_h5lite) {
    stop(
      "An HDF5 package is required for this function to work.\n",
      "Install one of:\n",
      "  rhdf5  (Bioconductor): install.packages('BiocManager'); ",
      "BiocManager::install('rhdf5')\n",
      "  h5lite (CRAN):         install.packages('h5lite')\n"
    )
  }
  if (has_rhdf5) "rhdf5" else "h5lite"
}

# ---- h5ls shim --------------------------------------------------------------

.h5_ls <- function(file) {
  backend <- .h5_backend()

  if (backend == "rhdf5") {
    return(rhdf5::h5ls(file))
  }

  # h5lite::h5_ls() returns a character vector of slash-separated paths with
  # no leading "/", e.g. "BONA/dp01/data/co2Turb/000_010_02m/rtioMoleDryCo2".
  # Reconstruct the data.frame schema that downstream code expects.
  raw <- h5lite::h5_ls(file)
  h   <- h5lite::h5_open(file)
  on.exit(h$close(), add = TRUE)

  is_ds <- vapply(raw, h$is_dataset, logical(1))

  # dirname("BONA") == "." for root-level items
  raw_dir <- dirname(raw)
  grp <- ifelse(raw_dir == ".", "/", paste0("/", raw_dir))

  data.frame(
    group = grp,
    name  = basename(raw),
    otype = ifelse(is_ds, "H5I_DATASET", "H5I_GROUP"),
    stringsAsFactors = FALSE
  )
}

# ---- h5read shim ------------------------------------------------------------

.h5_read <- function(file, name, read.attributes = FALSE) {
  backend <- .h5_backend()

  if (backend == "rhdf5") {
    return(rhdf5::h5read(file, name = name, read.attributes = read.attributes))
  }

  # h5lite backend
  data <- h5lite::h5_read(file, name)

  if (read.attributes) {
    anames <- base::try(h5lite::h5_attr_names(file, name), silent = TRUE)
    if (!inherits(anames, "try-error") && length(anames) > 0) {
      for (a in anames) {
        aval <- base::try(h5lite::h5_read(file, name, attr = a), silent = TRUE)
        if (!inherits(aval, "try-error")) {
          attr(data, a) <- aval
        }
      }
    }
  }

  data
}

# ---- batch read helper ------------------------------------------------------

# Read multiple datasets from one file, opening the file handle only once.
# For h5lite this is a meaningful I/O win; for rhdf5 it delegates to .h5_read().
.h5_read_batch <- function(file, names, read.attributes = FALSE) {
  backend <- .h5_backend()

  if (backend == "h5lite") {
    h <- h5lite::h5_open(file)
    on.exit(h$close(), add = TRUE)
    lapply(names, function(nm) {
      obj <- h$read(nm)
      if (read.attributes) {
        anames <- base::try(h$attr_names(nm), silent = TRUE)
        if (!inherits(anames, "try-error") && length(anames) > 0) {
          for (a in anames) {
            aval <- base::try(h$read(nm, attr = a), silent = TRUE)
            if (!inherits(aval, "try-error")) attr(obj, a) <- aval
          }
        }
      }
      obj
    })
  } else {
    # rhdf5: no persistent high-level handle; per-call reads (rhdf5 caches internally)
    lapply(names, function(nm) .h5_read(file, nm, read.attributes = read.attributes))
  }
}

# ---- h5readAttributes shim --------------------------------------------------

.h5_read_attributes <- function(file, name) {
  backend <- .h5_backend()

  if (backend == "rhdf5") {
    return(rhdf5::h5readAttributes(file, name = name))
  }

  # h5lite backend
  anames <- base::try(h5lite::h5_attr_names(file, name), silent = TRUE)
  if (inherits(anames, "try-error") || length(anames) == 0) {
    return(list())
  }

  result <- lapply(anames, function(a) {
    h5lite::h5_read(file, name, attr = a)
  })
  names(result) <- anames
  result
}
