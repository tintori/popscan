#' Takes a growth curve table and meta_with_minmax table and outputs an assortment of plots
#'
#' @param sd.table A long table with one row per image captured, with standard deviation of pixel intensity already calculated.
#' @param meta.tts A short table with one row per culture/plate/petri dish. Should include a time_to_starve column.
#' @param save.to.folder The folder where images will be saved. Defaults to "./tmp_plots".
#' @param color.var Which column name should determine the color aesthetic. Defaults to "condition".
#' @param facetwrap.var Which column name should determine the faceting strategy for a facet wrap. Defaults to "strain".
#' @param facetrow.var Which column name should determine the row variable for a facet grid. Defaults to NA.
#' @param facetcol.var Which column name should determine the column variable for a facet grid. Defaults to NA,.
#' @param plot.untrimmed.traces Plot each entire growth curve. Defaults to TRUE.
#' @param plot.trimmed.traces Plot just the lowest point to the highest point of each growth curve. Defaults to TRUE.
#' @param plot.ghost.curve Plot the trimmed curves on top of the faded out full curves. Defaults to TRUE.
#' @param plot.time.to.starve Plot just the number of hours from time fed to time starved. Defaults to TRUE.
#' @param p.width Force plot width. Defaults to NA.
#' @param p.height Force plot height. Defaults to NA.
#' @param p.suffix If plotting the same data multiple ways, include a suffix for the exported files, to distinguish each frrom from the others. Defaults to "" (nothing).
#' @import dplyr
#' @import ggplot2
#' @export
#' @examples
#' plotTraces()

plotTraces <- function(sd.table, meta.tts, 
                       save.to.folder="./tmp_plots", 
                       color.var = "condition",
                       facetwrap.var = "strain",
                       facetrow.var = NA,
                       facetcol.var = NA,
                       plot.untrimmed.traces = T,
                       plot.trimmed.traces = T,
                       plot.ghost.curve = T,
                       plot.time.to.starve = T,
                       p.width = NA,
                       p.height = NA,
                       p.suffix = ""){
    library(ggplot2)
    library(dplyr)
    theme_sophie = theme_bw()+
        theme(axis.line = element_blank(),
              panel.grid.major = element_blank(),
              panel.grid.minor = element_blank(),
              panel.background = element_blank(),
              strip.background = element_rect(fill="white"),
              axis.text.x = element_text(angle = 60, hjust=1))

    if(!dir.exists(save.to.folder)){dir.create(save.to.folder)}
    
    # set how many/which colors
    pinkgreen8 = c("#4d9221", "#7fbc41", "#b8e186", "#e6f5d0", "#fde0ef", "#f1b6da", "#de77ae", "#c51b7d", "#821252", "#960EBE", "#6600FF", "#5555FF", "#44AAFF", "#33FFFF")
    color_adding_order = c(1,8,6,3,7,2,5,4,9,10,11,12,13,14)
    custom_color = NULL
    if(!is.factor(meta.tts[[color.var]])){meta.tts[[color.var]] = as.factor(meta.tts[[color.var]])}
    tmp.color.ln = length( na.omit(levels(meta.tts[[color.var]]) ))
    if(tmp.color.ln==1){ 
        custom_color = scale_color_manual(values = "black", limits=c(ref.color))}
    if(tmp.color.ln %in% c(2:14)) {
        custom_color = scale_color_manual(values = pinkgreen8[sort(c(color_adding_order[1:tmp.color.ln]))],
                                          limits=na.omit(levels(meta.tts[[color.var]])), 
                                          drop = FALSE)
    }
    
    plotter.table = NULL
    plot.width = 7
    plot.height = 5
    
    plotter.table = sd.table %>%
        ungroup() %>%
        select(image_plate, timepoint, sd) %>% full_join(ungroup(meta.tts)) %>%
        mutate(tp_in_hours = as.numeric(difftime(tm(timepoint), tm(time_fed), units = "hours"))) %>%
        filter(!is.na(hours_to_starve))
    
    if(color.var %in% colnames(plotter.table)){
        plotter.table = plotter.table %>% mutate(colorer = .data[[color.var]])
    } else { plotter.table = plotter.table %>% mutate(colorer = NA) }
    
    if(facetwrap.var %in% colnames(plotter.table)){
        plotter.table = plotter.table %>% mutate(facet_wrap = .data[[facetwrap.var]])
        plot.width = ceiling(2*sqrt(length(unique(plotter.table$facet_wrap)))+2)
        plot.height = ceiling(2*sqrt(length(unique(plotter.table$facet_wrap))))
    }
    
    if(facetrow.var %in% colnames(plotter.table)){
        plotter.table = plotter.table %>% mutate(facet_row = .data[[facetrow.var]], 
                                                 facet_col = .data[[facetcol.var]])
        plot.width = ceiling(2*length(unique(plotter.table$facet_row))+2)
        plot.height = ceiling(2*length(unique(plotter.table$facet_col)))
    }

    if(!is.na(p.width)){plot.width = p.width}
    if(!is.na(p.height)){plot.height = p.height}
    
    # Untrimmed traces
    if(plot.untrimmed.traces){
        p = plotter.table %>% 
            ggplot(aes(x=tp_in_hours, y=sd, group=image_plate,
                       color=factor(colorer)))+
            geom_line() +
            custom_color +
            labs(x="Hours", y="Worm density\n(Standard deviation of pixel intensity)", 
                 color=NULL) +
            theme_sophie
        if("facet_wrap" %in% colnames(plotter.table)){ p = p + facet_wrap(~facet_wrap) }
        if("facet_row" %in% colnames(plotter.table)){ p = p + facet_wrap(facet_row~facet_col) }
        if(!"colorer" %in% colnames(plotter.table)){p = p + guides(color="none")}
        
        print(p)
        ggsave(paste0(save.to.folder, "/untrimmed_sd_curve", p.suffix, ".pdf"), device = "pdf",
               width = plot.width, height = plot.height) 
    }
    
    # Trimmed curves
    if(plot.trimmed.traces){
        p = ggplot() +
            geom_line(data = plotter.table %>% 
                          filter(!tm(timepoint)<sd_time_of_valley, !tm(timepoint)>sd_time_of_peak),
                      aes(x=tp_in_hours, y=sd, group=image_plate,
                       color=factor(colorer)))+
            custom_color +
            labs(x="Hours", y="Worm density\n(Standard deviation of pixel intensity)", 
                 color=NULL) +
            theme_sophie
        if("facet_wrap" %in% colnames(plotter.table)){ p = p + facet_wrap(~facet_wrap) }
        if("facet_row" %in% colnames(plotter.table)){ p = p + facet_wrap(facet_row~facet_col) }
        if(!"colorer" %in% colnames(plotter.table)){p = p + guides(color="none")}
        
        print(p)
        ggsave(paste0(save.to.folder, "/trimmed_sd_curve", p.suffix, ".pdf"), device = "pdf",
               width = plot.width, height = plot.height) 
    }
    
    # Ghost curve
    if(plot.ghost.curve){
        p = ggplot() +
            geom_line(data = plotter.table,
                      aes(x=tp_in_hours, y=sd, group=image_plate,
                          color=factor(colorer), alpha=.1))+
            geom_line(data = plotter.table%>% 
                          filter(!tm(timepoint)<sd_time_of_valley, !tm(timepoint)>sd_time_of_peak),
                      aes(x=tp_in_hours, y=sd, group=image_plate,
                          color=factor(colorer)))+
            custom_color +
            labs(x="Hours", y="Worm density\n(Standard deviation of pixel intensity)", 
                 color=NULL) +
            theme_sophie
            
        if("facet_wrap" %in% colnames(plotter.table)){ p = p + facet_wrap(~facet_wrap) }
        if("facet_row" %in% colnames(plotter.table)){ p = p + facet_wrap(facet_row~facet_col) }
        if(!"colorer" %in% colnames(plotter.table)){p = p + guides(color="none")}
        
        print(p)
        ggsave(paste0(save.to.folder, "/ghost_sd_curve", p.suffix, ".pdf"), device = "pdf",
               width = plot.width, height = plot.height) 
    }
    
    # Time to starve
    if(plot.time.to.starve){
        p = plotter.table %>% 
            select(intersect(colnames(plotter.table),
                             c("image_plate", "colorer", "hours_to_starve", "facet_wrap", "facet_row", "facet_col"))) %>% 
            distinct() %>% 
            ggplot(aes(x=colorer,
                       y=hours_to_starve, 
                       color=colorer))+
            geom_point(size=3)+
            custom_color +
            geom_point(shape=1, color="black", size=3)+
            labs(x=NULL, y="Hours to consume food", color=NULL)+
            theme_sophie
        
        if("facet_wrap" %in% colnames(plotter.table)){ p = p + facet_wrap(~facet_wrap) }
        if("facet_row" %in% colnames(plotter.table)){ p = p + facet_wrap(facet_row~facet_col) }
        if(!"colorer" %in% colnames(plotter.table)){p = p + guides(color="none")}
        
        print(p)
        ggsave(paste0(save.to.folder, "/hours_to_consume_food", p.suffix, ".pdf"), device = "pdf",
               width = plot.width, height = plot.height )
    }
}
