#' Parsing meta file
#'
#' This function cleans up the metadata table, and allows you to specify roles for columns.
#' @param in.table Path to the metadata table with one row per culture/plate/petri dish.
#' @param scan.dir FULL path to the directory containing the scanner images, if it exists.
#' @export
#' @examples
#' cleanMeta()
 
cleanMeta <- function(in.table, scandir){
    library(tidyverse)
    expDesign = read.csv2(in.table, sep = ",")

    # make crop directory
    cropdir = scandir
    if(substr(cropdir, nchar(cropdir),nchar(cropdir))=="/"){
        cropdir = substr(cropdir, 1,nchar(cropdir)-1)}
    cropdir = paste0(cropdir, "_cropped/")
    dir.create(cropdir, showWarnings = F)

    # add path to scans and crops
    expDesign = expDesign %>%
        mutate(
            path.to.scan = paste0(scandir, "/", image_strip),
            path.to.crop = paste0(cropdir, "/", image_plate)
        )
    return(expDesign)
}
