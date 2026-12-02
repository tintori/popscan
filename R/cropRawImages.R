#' Crop raw scanner images
#'
#' This function cleans up the metadata table, and allows you to specify roles for columns.
#' @param exp.design A table with one row per culture/plate/petri dish. Each column adds info about how to group, facet, color, etc the data points.
#' @param start.from If you started this process earlier and are continuing mid-way, specify the scan.prefix to start with.
#' @param patch.up If you did this process already but want to change the crop for one plate, specify the scan.prefix of the plate.
#' @param path.to.ij.jar Location of imageJ jar file. Defaults to "/Applications/ImageJ.app/Contents/Java/ij.jar".
#' @export
#' @examples
#' cropRawImages()

cropRawImages <- function(exp.design, 
                          start.from=NA, patch.up=NA,
                          path.to.ij.jar = "/Applications/ImageJ.app/Contents/Java/ij.jar"){
    if(!file.exists(path.to.ij.jar)){ quit("ERROR: I can't find the ij.jar file you specified.")}
    # Make imageJ macro and locate it
    write_ij_script(which.script = "crop_images")
    path.to.macro = paste0(find.package("popscan"), "/imageJ/crop_circles.txt")
    # Set counter, which is only used for "start.from" option
    counter=0 

    library(tidyverse)
    
    for(tmp.scan in unique(exp.design[which(!is.na(exp.design$image_strip)),"image_strip"])){
        
        # If "start.from", skip everything until the start.from prefix matches
        if(!is.na(start.from)){
            if(tmp.scan == start.from){counter = counter +1}
            if(counter == 0) {next}
        }
        
        # If "patch.up", skip everything except the one patch.from prefix
        if(!is.na(patch.up)){
            if(tmp.scan != patch.up){next}
        }
        
        print(tmp.scan)
        
        # Get coordinates from metadata file
        tmp.row = which(exp.design$image_strip==tmp.scan)[1]
        tmp.path.and.strip = exp.design[tmp.row,"path.to.scan"]
        tmp.strip = exp.design[tmp.row,"image_strip"]
        tmp.infolder = gsub(pattern = tmp.strip, replacement = "", x = tmp.path.and.strip)
        while(substr(tmp.infolder,nchar(tmp.infolder), nchar(tmp.infolder)) =="/"){tmp.infolder = substr(tmp.infolder, 1, nchar(tmp.infolder)-1)}


        tmp.coordsets = ""
        for(tmp.crop in exp.design$row[which(exp.design$image_strip==tmp.scan & !is.na(exp.design$crop.coords))]){
            if(exp.design[which(exp.design$row==tmp.crop & exp.design$image_strip==tmp.scan), "clean"]==FALSE & 
                exp.design[which(exp.design$row==tmp.crop & exp.design$image_strip==tmp.scan), "starved"]==FALSE){
                print(paste0("Skipping ", tmp.scan, " crop ", tmp.crop, " because it was annotated to be skipped (contaminated or unfinished)"))
                next
            }
            tmp.coordsets = paste(tmp.coordsets, tmp.crop, 
                                  exp.design$crop.coords[which(exp.design$image_strip==tmp.scan & 
                                                                   exp.design$row==tmp.crop)], 
                                  collapse = " ")
        }
        
        # Make the imageJ command and run
        tmp.command = paste0("java -jar ", path.to.ij.jar, " --console -macro ", path.to.macro, " '",
                             tmp.infolder, " ",
                             tmp.scan, " ",
                             tmp.coordsets, "'")
        system(tmp.command, ignore.stdout = TRUE, intern=TRUE, ignore.stderr = TRUE)
    }
}
