#' Creating an experimental design, including a metadata file and graphic floorplans
#'
#' This function creates and randomized layout for a scanner experiment and outputs a metadata table and images of the floorplans for placing plates on scanners.
#' @param strains A vector of all the strains used in the experiment. If strains are not relevant to this experiment, provide a vector of whatever variable is relevant.
#' @param conditions A vector with conditions tested on each strain. If conditions are not relevant to this experiment, provide a vector of whatever variable is relevant.
#' @param rep_num An integer specifying the number of replicates needed for each strain x condition combination.
#' @param output_path FULL path to the directory which will contain the exported metadata and layout files.
#' @param exp_prefix The descriptive name each image file will begin with (i.e. "N2_pilot_exp")
#' @param seed If you wish to recreate a previous layout, provide the seed number that layout was built using.
#' @export
#' @examples
#' make_exp_design()

make_exp_design <- function(
        strains,
        conditions,
        rep_num,
        output_path,
        exp_prefix,
        seed = "random"){
    
    library(tidyverse)
    
    # initial calculations
    library(tidyverse)
    total_plates = length(strains)*length(conditions)*rep_num
    reps = paste0("r", 1:rep_num)
    scanners = ceiling(total_plates/32)
    plates_per_rack = total_plates/scanners
    plate_labels = paste(
        rep(paste(rep(strains, length(conditions)),
                  rep(conditions, each = length(strains)),
                  sep="_"),
            length(reps)),
        rep(reps, each=(length(strains)*length(conditions))), sep = "_")
    
    sc1_rack_positions = paste(c(rep("col1", 4), rep("col2", 3), rep("col3", 4), rep("col4", 3),
                                 rep("col5", 4), rep("col6", 3), rep("col7", 4), rep("col8", 3),
                                 rep("col9", 4)),
                               c(rep(c("row1","row2","row3","row4","row1.5","row2.5","row3.5"), 4),
                                 "row1","row2","row3","row4"),
                               sep="_")
    exp_rack_positions = paste(rep(paste0("sc", LETTERS[1:scanners]), each = length(sc1_rack_positions)),
                               rep(sc1_rack_positions, scanners), sep="_")
    
   # establish the floorplan
    floorplan_table = data.frame(location=exp_rack_positions,
                                    sample = c(plate_labels, rep("blank", length(exp_rack_positions)-length(plate_labels)))) %>%
        separate(col = location, into = c("scanner", "column", "row"), sep = "_", remove = F)
    
    # set seed
    if(seed == "random"){
        seed = sample(1:1000000, 1)
    }
    set.seed(seed)
    
    # randomize and check
    for(tmp_sc in unique(floorplan_table$scanner)){
        floorplan_table[which(floorplan_table$scanner==tmp_sc),"sample"] = sample(floorplan_table[which(floorplan_table$scanner==tmp_sc),"sample"])
    }
    
    floorplan_table = floorplan_table %>%
        filter(sample != "blank")
    
    floorplan_table = floorplan_table %>%
        separate(col = sample, into = c("strain", "condition", "replicate"), sep = "_", remove = F)%>%
        mutate(scanner = substr(scanner, 3,3),
                column = as.integer(substr(column, 4,4)),
                row = as.numeric(substr(row,4,nchar(row)))) %>%
        mutate(row_plottable = row) %>%
        mutate(row = floor(row)) %>%
        select(location, scanner, column, row, row_plottable, sample, strain, condition, replicate)
    #floorplan_table <<- floorplan_table     
    
    # visualize
    dir.create(paste0(output_path, "_floorplan"), showWarnings = F)
    len_strain = length(unique(floorplan_table$strain))
    len_condition = length(unique(floorplan_table$condition))
    colorer = "strain"
    shaper = "condition"
    if(len_condition > len_strain){
        colorer = "condition"
        shaper = "strain"
    }
    floorplan_table %>%
        ggplot(aes(x=column, y=row, color=.data[[colorer]], shape=.data[[shaper]]))+ 
        facet_grid(.~scanner)+
        scale_x_reverse(breaks=c(1,3,5,7,9), limits=c(10,0))+
        scale_y_reverse(limits=c(4.2,0.8))+
        geom_point(size=7)+ 
        geom_text(aes(x=column, y=row-.06, label=.data[[colorer]]), color="black", size=1.5)+
        geom_text(aes(x=column, y=row, label=.data[[shaper]]), color="black", size=1.5)+
        geom_text(aes(x=column, y=row+.06, label=replicate), color="black", size=1.5)+
        ggtitle(label = paste0("seed = ", seed))+
        theme_bw()+theme(panel.grid = element_blank(), 
                         plot.title = element_text(size = 5))
    
    ggsave(filename = paste0(output_path, "_floorplan/all_together.pdf"),
           device = "pdf", width = 2+2*scanners, height = 4)
    ggsave(filename = paste0(output_path, "_floorplan/all_together.png"),
           device = "png", width = 2+2*scanners, height = 4)
    
    # break down into strains
    floorplan_table %>%
        #     ggplot(aes(x=column, y=row, color=strain, shape = condition))+
        ggplot(aes(x=column, y=row, color=.data[[colorer]], shape=.data[[shaper]]))+ 
        facet_grid(strain~scanner)+
        scale_x_reverse(breaks=c(1,3,5,7,9), limits=c(10,0))+
        scale_y_reverse(limits=c(4.2,0.8))+
        geom_point(size=7)+
        theme_bw()+theme(panel.grid = element_blank())
    ggsave(filename = paste0(output_path, "_floorplan/by_just_strain.pdf"),
           device = "pdf", width = 7, height = 10) # could be 4+2*extrafacets
    
    # and strain*condition
    floorplan_table %>%
        #    ggplot(aes(x=column, y=row, color=strain, shape = condition))+
        ggplot(aes(x=column, y=row, color=.data[[colorer]], shape=.data[[shaper]]))+ 
        facet_grid(strain*condition~scanner)+
        scale_x_reverse(breaks=c(1,3,5,7,9), limits=c(10,0))+
        scale_y_reverse(limits=c(4.2,0.8))+
        geom_point(size=7)+
        theme_bw()+theme(panel.grid = element_blank())
    ggsave(filename = paste0(output_path, "_floorplan/by_strain_and_condition.pdf"),
           device = "pdf", width = 7, height = 42)  # could be 4+2*extrafacets   24
    
    # export a meta table
    floorplan_table = floorplan_table %>%
        mutate(image_strip = paste0(exp_prefix, "_sc", scanner, ".strip", column)) %>%
        mutate(image_plate = paste0(row, "_", exp_prefix, "_sc", scanner, ".strip", column)) %>%
        mutate(time_fed = "YY-MM-DD_hh-mm",
               trim_before = NA, trim_after = NA, clean = T, starved = T)
    floorplan_table %>%
        write.csv(file = paste0(output_path, "_meta.csv"), quote = F, row.names = F)
    floorplan_table <<- floorplan_table
    
    # report seed, in case we wish to recreate this run
    message(paste("seed = ", seed))
    scanner_names = floorplan_table %>%
        mutate(image_scanner = paste0(exp_prefix, "_sc", scanner)) %>%
        select(image_scanner) %>%
        distinct() %>% unlist()

    message(paste0("\nWhen you set up your scanners, make sure to set the image prefixes to:"))
    message(paste(scanner_names %>% as.vector(), collapse = "\n"))

    
}
