##############################################################################################
#' @title Extract list of eddy covariance tables from HDF5 files

#' @author
#' Claire Lunch \email{clunch@battelleecology.org}

#' @description
#' Extracts a list of table metadata from a single HDF5 file. Specific to eddy covariance data product: DP4.00200.001. Can inform inputs to stackEddy(); variables listed in 'name' are available inputs to the 'var' parameter in stackEddy().
#'
#' @param filepath The folder containing the H5 file [character]

#' @return A data frame of the metadata for each data table in the HDF5 file

#' @examples
#' \dontrun{
#' # read variables from a file in a hypothetical filepath
#' ec.vars <- getVarsEddy(filepath='/data/NEON.D19.BONA.DP4.00200.001.nsae.2017-12.basic.h5')
#' }

#' @references
#' License: GNU AFFERO GENERAL PUBLIC LICENSE Version 3, 19 November 2007

#' @export

# changelog and author contributions / copyrights
#   Claire Lunch (2019-06-07)
#     partially adapted from eddy4R.base::def.hdf5.extr() authored by David Durden
##############################################################################################

getVarsEddy <- function(filepath) {
  
  # check for an HDF5 backend (rhdf5 or h5lite)
  .h5_backend()

  listObj <- base::try(.h5_ls(filepath), silent=T)
    
  if(inherits(listObj, "try-error")) {
    stop(paste(filepath, " could not be read.", sep=""))
    }
    
  listDataObj <- listObj[listObj$otype == "H5I_DATASET",]

  # Parse group paths into component columns (replaces tidyr::separate)
  parts <- strsplit(listDataObj$group, "/", fixed=TRUE)
  listObjSpl <- listDataObj[, setdiff(names(listDataObj), "group"), drop=FALSE]
  listObjSpl$site      <- vapply(parts, function(x) if(length(x)>=2) x[2] else NA_character_, "")
  listObjSpl$level     <- vapply(parts, function(x) if(length(x)>=3) x[3] else NA_character_, "")
  listObjSpl$category  <- vapply(parts, function(x) if(length(x)>=4) x[4] else NA_character_, "")
  listObjSpl$system    <- vapply(parts, function(x) if(length(x)>=5) x[5] else NA_character_, "")
  listObjSpl$horvertmi <- vapply(parts, function(x) if(length(x)>=6) x[6] else NA_character_, "")
  listObjSpl$subsys    <- vapply(parts, function(x) if(length(x)>=7) x[7] else NA_character_, "")

  # Split horvertmi into hor/ver/tmi, fill="left" means right-align
  hvparts <- strsplit(listObjSpl$horvertmi, "_", fixed=TRUE)
  nhvp <- vapply(hvparts, length, integer(1))
  listObjSpl$hor <- vapply(hvparts, function(x) if(length(x)>=3) x[length(x)-2] else NA_character_, "")
  listObjSpl$ver <- vapply(hvparts, function(x) if(length(x)>=2) x[length(x)-1] else NA_character_, "")
  listObjSpl$tmi <- vapply(hvparts, function(x) if(length(x)>=1) x[length(x)]   else NA_character_, "")
  listObjSpl$oth <- NA_character_
  listObjSpl$oth[which(is.na(suppressWarnings(as.numeric(listObjSpl$ver))))] <-
    listObjSpl$ver[which(is.na(suppressWarnings(as.numeric(listObjSpl$ver))))]
  listObjSpl$ver[which(is.na(suppressWarnings(as.numeric(listObjSpl$ver))))] <- NA
  
  return(listObjSpl)
  
}
