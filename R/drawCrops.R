#' Define crop coordinates
#'
#' This function opens scanner images in imageJ, prompts you to draw the cropping circle, and saves the coordinates.
#' @param exp.design A table with one row per culture/plate/petri dish. Each column adds info about how to group, facet, color, etc the data points.
#' @param start.from If you started this process earlier and are continuing mid-way, specify the image_strip to start with.
#' @param patch.up If you did this process already but want to change the crop for one plate, specify the image_strip of the plate.
#' @param save.to.file Location where crop coordinates will be saved. Defaults to "./tmp_meta_with_crop_coords.csv"
#' @param path.to.ij.jar Location of imageJ jar file. Defaults to "/Applications/ImageJ.app/Contents/Java/ij.jar".
#' @export
#' @examples
#' drawCrops()

drawCrops <- function(exp.design, 
                      start.from=NA, patch.up=NA, 
                      save.to.file="./tmp_meta_with_crop_coords.csv",
                      path.to.ij.jar = "/Applications/ImageJ.app/Contents/Java/ij.jar"){

    # Check that imageJ is there
    if(!file.exists(path.to.ij.jar)){ quit(paste0("ERROR: I can't find the ij.jar file you specified - ", path.to.ij.jar))}

    # Make sure "save.to.file" is a file and not a directory
    if(substr(save.to.file, nchar(save.to.file), nchar(save.to.file))=="/"){save.to.file = paste0(save.to.file, "tmp_meta_with_crop_coords.csv")}
    if(dir.exists(save.to.file)){save.to.file = paste0(save.to.file, "/tmp_meta_with_crop_coords.csv")}
    write("", save.to.file)

    # Make imageJ macro
    write_ij_script(which.script = "draw_crops")
    path.to.macro = paste0(find.package("popscan"), "/define_circles.txt")
    countr=0
    starter.coords = "0 0 0 0" 
    for(tmp.row in match(unique(exp.design$image_strip), exp.design$image_strip)){
        # If "start.from", skip everything until the start.from prefix matches
        if(!is.na(start.from)){
            start.row = match(start.from, exp.design$image_strip)
            if(tmp.row < start.row){next}
        }
        # If "patch.up", skip everything except the one patch.from prefix
        if(!is.na(patch.up)){
            patch.row = match(patch.up, exp.design$image_strip)
            if(tmp.row != patch.row){next}
        }
        if(countr==1){break}
        
        # Locate the file series, and then locate the last file in the series
        tmp.path.and.scan = exp.design$path.to.scan[tmp.row]
        tmp.scan.name = exp.design$image_strip[tmp.row]
        tmp.scan.path = gsub(pattern = tmp.scan.name, replacement = "", x = tmp.path.and.scan)
        tmp.scan.file = NULL
        tmp.scan.file = list.files(path = tmp.scan.path, pattern = tmp.scan.name)
        if(length(tmp.scan.file)==0){
            print(paste0("Skipping ", tmp.scan.name, " because there are no files that match that prefix"))
            next
        }
        tmp.scan.file = tmp.scan.file[length(tmp.scan.file)]
        tmp.crops = unique(exp.design[which(exp.design$image_strip==tmp.scan.name),"row"])
        for(tmp.crop in tmp.crops){
            if(exp.design[which(exp.design$row==tmp.crop & exp.design$image_strip==tmp.scan.name),"clean"] == FALSE){
                print(paste0("Skipping ", tmp.scan.name, " crop ", tmp.crop, " because it was annotated as contaminated"))
                next
            } 
            if(exp.design[which(exp.design$row==tmp.crop & exp.design$image_strip==tmp.scan.name),"starved"] == FALSE ){
                print(paste0("Skipping ", tmp.scan.name, " crop ", tmp.crop, " because it was annotated to be skipped (either contaminated or not completed)"))
                next
            }
            print(paste0("Setting crop coordinates for crop ", tmp.crop, " out of ", length(tmp.crops), " (", tmp.crop, "_", tmp.scan.name, ")" ))
            tmp.command = paste0("java -jar ", path.to.ij.jar, " --console -macro ", path.to.macro, " '", tmp.scan.path, "/", tmp.scan.file, " ", tmp.crop, " ", starter.coords, "'")
            system(tmp.command, ignore.stdout = TRUE, intern=TRUE, ignore.stderr = TRUE)
            tmp.log = read.csv2("tmp_wormscanR_imageJ_log.txt", header = F)
#            print(tmp.log)
            if(strsplit(tmp.log[nrow(tmp.log),1], split = " ")[[1]][1] == "0" &
               strsplit(tmp.log[nrow(tmp.log),1], split = " ")[[1]][2] == "0"){
                print("Canceled")
                countr=1
                break
            }
            exp.design[which(exp.design$image_strip == tmp.scan.name & 
                                 exp.design$row==tmp.crop),"crop.coords"] = 
                tmp.log[nrow(tmp.log),1]
#            print(tmp.log[nrow(tmp.log),1])
            starter.coords <- tmp.log[nrow(tmp.log),1]
        }
    }
    system("rm tmp_wormscanR_imageJ_log.txt")
    write.csv(exp.design, file = save.to.file, quote = F, row.names = F)
    print(paste0("Updated table returned, and also written to ", save.to.file))
    return(exp.design)
}

