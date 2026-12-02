#' Convert images to pixel intensity frequency tables
#'
#' This function opens (cropped) scanner images in imageJ and calculates how many pixels there are of each pixel intensity (from white to black). Returns a table.
#' @param exp.design A table with one row per culture/plate/petri dish. Each column adds info about how to group, facet, color, etc the data points.
#' @param start.from If you started this process earlier and are continuing mid-way, specify the image_plate to start with.
#' @param patch.up If you did this process already but want to change the crop for one plate, specify the image_plate of the plate.
#' @param path.to.ij.jar Location of imageJ jar file. Defaults to "/Applications/ImageJ.app/Contents/Java/ij.jar".
#' @export
#' @examples
#' pixelTables()

pixelTables <- function(exp.design, 
                        start.from=NA, patch.up=NA, 
                        path.to.ij.jar = "/Applications/ImageJ.app/Contents/Java/ij.jar"){
    if(!file.exists(path.to.ij.jar)){ quit("ERROR: I can't find the ij.jar file you specified.")}
    # Make imageJ macro and locate it
    write_ij_script(which.script = "pix_int")
    path.to.macro = paste0(find.package("popscan"), "/imageJ/tabulate_pix_int.txt")
    # Set counter, which is only used for "start.from" option
    counter=0 
    for(tmp.row in match(unique(exp.design$path.to.crop), exp.design$path.to.crop)){
        tmp.scan = exp.design$image_plate[tmp.row]
        tmp.folder = exp.design$path.to.crop[tmp.row]
        print(tmp.scan)

        # If "start.from", skip everything until the start.from prefix matches
        if(!is.na(start.from)){
            if(tmp.scan == start.from){counter = counter +1}
            if(counter == 0) {next}
        }
        
        # If "patch.up", skip everything except the one patch.from prefix
        if(!is.na(patch.up)){
            if(tmp.scan != patch.up){next}
        }
        
        # If there are no crops for this, keep moving
        if(!dir.exists(tmp.folder)){next}
        
        if(exp.design$clean[tmp.row] == FALSE){next}
        if(exp.design$starved[tmp.row] == FALSE){next}
        tmp.command = paste0("java -jar ", path.to.ij.jar, " --console -macro ", path.to.macro, " '",
                             tmp.folder, "'")
#        print(tmp.command)
        system(tmp.command, ignore.stdout = TRUE, intern=TRUE, ignore.stderr = TRUE)
    }
    
}
