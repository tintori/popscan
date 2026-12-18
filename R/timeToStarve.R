#' Takes a growth curve and finds the peak, calculating hours from feeding to starvation
#'
#' This function accepts a table with a "sd" value (standard deviation of pixel intensity) for each image captured in a time course. It finds the peak and calculates the time of starvation.
#' @param sd.table A table with one row per image captured, with standard deviation of pixel intensity already calculated.
#' @param inspect.each Allows you to inspect each trace by eye to make sure the min and max points of the growth curve are correctly IDed, and edit the "trim_before" and "trim_after" specifications, if not.
#' @param save.to.file Location to save the new meta file, now with peak and valley values, and edited trim_before and trim_afters. Defaults to "./tmp_meta_with_time_to_starve.csv"
#' @import dplyr
#' @export
#' @examples
#' timeToStarve()

timeToStarve <- function(sd.table, 
                         inspect.all = T,
                         inspect.each = T, 
                         save.to.file = "./tmp_meta_with_time_to_starve.csv"){
    library(dplyr)
    
    # Make sure "save.to.file" is a file and not a directory
    if(substr(save.to.file, nchar(save.to.file), nchar(save.to.file))=="/"){save.to.file = paste0(save.to.file, "tmp_meta_with_time_to_starve.csv")}
    if(dir.exists(save.to.file)){save.to.file = paste0(save.to.file, "/tmp_meta_with_time_to_starve.csv")}
    write("", save.to.file)

    # find the max, min before the max, and time to starve
    sd.table.traits = sd.table

    # if inspect all is on, plot all the lines at once and ask if trimming is needed
    while(inspect.all){
        p = ggplot(sd.table.traits, aes(x=tm(timepoint), y=sd, group=sample, color = strain))+geom_line()+theme_minimal()
        print(p)

        min.tm = sd.table.traits$timepoint[which(tm(sd.table.traits$timepoint) == min(tm(sd.table.traits$timepoint), na.rm = T))[1]]
        max.tm = sd.table.traits$timepoint[which(tm(sd.table.traits$timepoint) == max(tm(sd.table.traits$timepoint), na.rm = T))[1]]

        usr.input = readline(prompt = paste0("RESPONSE NEEDED: Do you want to trim ends off of ALL samples?\n",
                                        "     If so, write a new range in <YY-MM-DD_hh-mm, YY-MM-DD_hh-mm> format.\n",
                                        "     Or hit [enter] and the default will be '", min.tm, ", ", max.tm, "'"))
        if(usr.input==""){
            inspect.all = F
            next
        } else {
            usr.input = gsub(pattern = c("'|\"|>|<|[|]"),replacement = "", x = usr.input)
            usr.input = strsplit(usr.input, split = ",")[[1]]
            min.tm = trimws(usr.input[1])
            max.tm = trimws(usr.input[2])
        }

        old.rowcount = nrow(sd.table.traits)
        sd.table.traits = sd.table.traits %>%
            filter(tm(timepoint)>tm(min.tm),
                    tm(timepoint)<tm(max.tm))
        new.rowcount = nrow(sd.table.traits)
        print(paste0("That cleared ", old.rowcount-new.rowcount, " rows of data out of ", old.rowcount))

        p = ggplot(sd.table.traits, aes(x=tm(timepoint), y=sd, group=sample, color = strain))+geom_line()+theme_minimal()
        print(p)

        usr.input = readline(prompt = "RESPONSE NEEDED: Good?\n     If yes, hit [enter].\n     If no because you want to keep trimming, type a new range and hit [enter].\n     If no because you've overtrimmed, cancel out and try again.")
        if(usr.input==""){
            inspect.all = F
        } else {
            usr.input = gsub(pattern = c("'|\"|>|<|[|]"),replacement = "", x = usr.input)
            usr.input = strsplit(usr.input, split = ",")[[1]]
            min.tm = trimws(usr.input[1])
            max.tm = trimws(usr.input[2])
            
            old.rowcount = nrow(sd.table.traits)
            sd.table.traits = sd.table.traits %>%
                filter(tm(timepoint)>tm(min.tm),
                       tm(timepoint)<tm(max.tm))
            new.rowcount = nrow(sd.table.traits)
            print(paste0("That cleared ", old.rowcount-new.rowcount, " rows of data out of ", old.rowcount))
        }
    }
    
    if("trim_before" %in% colnames(sd.table.traits)){
        sd.table.traits = sd.table.traits %>%
            mutate(sd=replace(sd, tm(timepoint)<tm(trim_before), 0))
    } else(sd.table.traits[,"trim_before"] = NA)
    if("trim_after" %in% colnames(sd.table.traits)){
        sd.table.traits = sd.table.traits %>%
            mutate(sd=replace(sd, tm(timepoint)>tm(trim_after), 0))
    } else(sd.table.traits[,"trim_after"] = NA)
    
    sd.table.traits = sd.table.traits %>% filter(clean == T, starved == T)
    sd.table.traits = sd.table.traits %>% 
        filter(!is.na(sd)) %>%
        ungroup() %>%
        # Find max sd min, max, values, and timepoints for such
        group_by_at(c("image_plate", "time_fed", "trim_before", "trim_after")) %>%
        summarise(
            sd_peak_value=max(sd[tm(timepoint)>(tm(timepoint[1])+1)], na.rm = T),
            sd_time_of_peak=tm(timepoint[which(sd==sd_peak_value&tm(timepoint)>(tm(timepoint[1])+1))][1]),
            sd_valley_value=min(min(sd[which(tm(timepoint)<sd_time_of_peak)]), sd_peak_value, na.rm = T),
            sd_time_of_valley=tm(tail(timepoint[which(sd==sd_valley_value & tm(timepoint)<=sd_time_of_peak)],n=1))
        ) %>%
        mutate(hours_to_starve = as.numeric(difftime(sd_time_of_peak, tm(time_fed), units = "hours")))
    
    # If option to inspect each by eye is selected, run through each sample
    sd.table = full_join(sd.table, sd.table.traits) %>% filter(tm(timepoint)>tm(min.tm),
                                                               tm(timepoint)<tm(max.tm)) %>% 
        ungroup() %>%
        mutate(numb = as.integer(as.factor(image_plate)))
    if(inspect.each==T){
        p1 = ggplot()+
            geom_line(data = sd.table, 
                   aes(x=tm(timepoint), y=sd, group=sample), color="gray")+
            geom_line(data = sd.table %>% 
                          filter(tm(timepoint)<=sd_time_of_peak, tm(timepoint)>=sd_time_of_valley), 
                      aes(x=tm(timepoint), y=sd, group=sample), color="black")+
            theme_minimal()+
            facet_wrap(~numb, scales = "free")+
            labs(x="time", y="worm density") + theme(axis.text = element_blank())
        suppressMessages(print(p1))
        target.trimmer = readline(prompt = "RESPONSE NEEDED: Do you want to adjust any of these peaks?\n     If the black part of the line does not end where you think the population maxed out,\n     enter the number of the facet so you can adjust it.\n     If they all look good, just hit [enter].")
        
        while(target.trimmer!=""){
            target.trimmer = as.integer(target.trimmer)
            target.image_plate = sd.table %>% as.data.frame() %>%
                filter(numb==target.trimmer) %>%
                select(image_plate) %>% distinct() %>% unlist()
            
            p2 = ggplot()+
                geom_line(data = sd.table %>% as.data.frame() %>% filter(numb==target.trimmer), 
                          aes(x=tm(timepoint), y=sd, group=sample), color="gray")+
                geom_line(data = sd.table %>% as.data.frame() %>% filter(numb==target.trimmer,
                                                     tm(timepoint)<=sd_time_of_peak, tm(timepoint)>=sd_time_of_valley), 
                          aes(x=tm(timepoint), y=sd, group=sample), color="black")+
                theme_minimal()+
                labs(x="time", y="worm density", title=paste0(target.trimmer, " - ", 
                                                              data = sd.table %>% filter(numb==target.trimmer) %>% 
                                                                  select(image_plate) %>% distinct() %>% as.character()))
            suppressMessages(print(p2) )
            
            min.tm = sd.table %>% as.data.frame() %>%
                filter(numb==target.trimmer) %>%
                arrange(tm(timepoint)) %>% slice(1) %>%
                mutate(min = max(tm(timepoint), tm(trim_before), na.rm = T)) %>% select(min) %>% untm()
            min.tm = min.tm[1,1]
            max.tm = sd.table %>% as.data.frame() %>%
                filter(numb==target.trimmer) %>%
                arrange(desc(tm(timepoint))) %>% slice(1) %>%
                mutate(max = min(tm(timepoint), tm(trim_after), na.rm = T)) %>% select(max) %>% untm()
            max.tm = max.tm[1,1]

            usr.input = readline(prompt = paste0("RESPONSE NEEDED: Do you want to clip the ends?\n",
                                                 "\t- If so, write a new range in <YY-MM-DD_hh-mm, YY-MM-DD_hh-mm> format.\n",
                                                 "\t- If you want to remove this sample entirely, enter 'x'.\n",
                                                 "\t- Or hit [enter] to keep '", min.tm, ", ", max.tm, "'"))
            if(usr.input==""){
                p1 = ggplot()+
                    geom_line(data = sd.table, 
                              aes(x=tm(timepoint), y=sd, group=sample), color="gray")+
                    geom_line(data = sd.table %>% 
                                  filter(tm(timepoint)<=sd_time_of_peak, tm(timepoint)>=sd_time_of_valley), 
                              aes(x=tm(timepoint), y=sd, group=sample), color="black")+
                    theme_minimal()+
                    facet_wrap(~numb, scales = "free")+
                    labs(x="time", y="worm density") + theme(axis.text = element_blank())
                suppressMessages(print(p1))
                target.trimmer = readline(prompt = "RESPONSE NEEDED: Do you want to adjust any of these peaks?\n     If the black part of the line does not end where you think the population maxed out,\n     enter the number of the facet so you can adjust it.\n     If they all look good, just hit [enter].")
            } else if(usr.input %in% c("x", "X")){
                sd.table = sd.table %>% 
                    filter(numb!=target.trimmer)
                p1 = ggplot()+
                    geom_line(data = sd.table, 
                              aes(x=tm(timepoint), y=sd, group=sample), color="gray")+
                    geom_line(data = sd.table %>% filter(tm(timepoint)<=sd_time_of_peak, tm(timepoint)>=sd_time_of_valley), 
                              aes(x=tm(timepoint), y=sd, group=sample), color="black")+
                    theme_minimal()+
                    facet_wrap(~numb, scales = "free")+
                    labs(x="time", y="worm density") + theme(axis.text = element_blank())
                suppressMessages(print(p1))
                target.trimmer = readline(prompt = "RESPONSE NEEDED: Do you want to adjust any of these peaks?\n     If the black part of the line does not end where you think the population maxed out,\n     enter the number of the facet so you can adjust it.\n     If they all look good, just hit [enter].")
            } 
            while(usr.input!=""){
                usr.input1 = gsub(pattern = c("'|\"|>|<|[|]"),replacement = "", x = usr.input)
                usr.input2 = strsplit(usr.input1, split = ",")[[1]]
                usr.min.tm = trimws(usr.input2[1])
                usr.max.tm = trimws(usr.input2[2])
                
                # check if the format is right
                while( (is.na(tm(usr.min.tm)) | is.na(tm(usr.max.tm))  & usr.input!="")){
                    usr.input = readline(prompt = "TRY AGAIN: The format must be <YY-MM-DD_hh-mm, YY-MM-DD_hh-mm> (or [enter] for no change).   ")
                }

                # Once the format is confirmed, re-do the min biz
                sd.patch = sd.table %>% as.data.frame() %>% filter(numb==target.trimmer, 
                                                        tm(timepoint)>=tm(usr.min.tm), tm(timepoint)<=tm(usr.max.tm))
       #         if(!is.na(tmp.trim_after)){ sd.patch = sd.patch %>% filter(tm(timepoint)<tm(tmp.trim_after)) }
       #         if(!is.na(tmp.trim_after)){ sd.patch = sd.patch %>% filter(tm(timepoint)<tm(tmp.trim_after)) }
       #         tmp.trim_before = usr.input
                
                # Rerun the peak and valley finding lines
                sd.patch = sd.patch %>%
                    group_by(image_plate, time_fed) %>%
                    # Find max sd min, max, values, and timepoints for such
                    summarise(
                        sd_peak_value=max(sd[tm(timepoint)>(tm(timepoint[1])+1)], na.rm = T),
                        sd_time_of_peak=tm(timepoint[which(sd==sd_peak_value&tm(timepoint)>(tm(timepoint[1])+1))][1]),
                        sd_valley_value=min(min(sd[which(tm(timepoint)<sd_time_of_peak)]), sd_peak_value, na.rm = T),
                        sd_time_of_valley=tm(tail(timepoint[which(sd==sd_valley_value & tm(timepoint)<=sd_time_of_peak)],n=1))
                    ) %>%
                    mutate(hours_to_starve = as.numeric(difftime(sd_time_of_peak, tm(time_fed), units = "hours")))
                
                # Put these new peak and valley values into the traits table
                tmp.row = which(sd.table.traits$image_plate==target.image_plate)
                sd.table.traits[tmp.row,c("sd_peak_value", "sd_time_of_peak", "sd_valley_value", "sd_time_of_valley", "hours_to_starve")] =
                    sd.patch[1,c("sd_peak_value", "sd_time_of_peak", "sd_valley_value", "sd_time_of_valley", "hours_to_starve")]
                # And put the new peak and valley values into the big sd table
                tmp.row = which(sd.table$image_plate==target.image_plate)
                sd.table[tmp.row,c("sd_peak_value", "sd_time_of_peak", "sd_valley_value", "sd_time_of_valley", "hours_to_starve")] =
                    sd.patch[1,c("sd_peak_value", "sd_time_of_peak", "sd_valley_value", "sd_time_of_valley", "hours_to_starve")]
                # # Put the new trim_befoe value into the meta table
                # if(!is.na(tm(usr.input))){sd.table.traits[which(sd.table.traits$image_plate==tmp.grouper),"trim_before"] = usr.input}
                
                # Replot everyone and ask again
                p2 = ggplot()+
                    geom_line(data = sd.table %>% as.data.frame() %>% filter(numb==target.trimmer), 
                              aes(x=tm(timepoint), y=sd, group=sample), color="gray")+
                    geom_line(data = sd.table %>% as.data.frame() %>% filter(numb==target.trimmer,
                                                                             tm(timepoint)<=sd_time_of_peak, tm(timepoint)>=sd_time_of_valley), 
                              aes(x=tm(timepoint), y=sd, group=sample), color="black")+
                    theme_minimal()+
                    labs(x="time", y="worm density", title=paste0(target.trimmer, " - ", 
                                                                  data = sd.table %>% filter(numb==target.trimmer) %>% 
                                                                      select(image_plate) %>% distinct() %>% as.character()))
                suppressMessages(print(p2) )
                
                min.tm = sd.table %>% as.data.frame() %>%
                    filter(numb==target.trimmer) %>%
                    arrange(tm(timepoint)) %>% slice(1) %>%
                    mutate(min = max(tm(timepoint), tm(trim_before), na.rm = T)) %>% select(min) %>% untm()
                min.tm = min.tm[1,1]
                max.tm = sd.table %>% as.data.frame() %>%
                    filter(numb==target.trimmer) %>%
                    arrange(desc(tm(timepoint))) %>% slice(1) %>%
                    mutate(max = min(tm(timepoint), tm(trim_after), na.rm = T)) %>% select(max) %>% untm()
                max.tm = max.tm[1,1]
                
                usr.input = readline(prompt = paste0("RESPONSE NEEDED: Do you want to clip the ends?\n",
                                                     "\t- If so, write a new range in <YY-MM-DD_hh-mm, YY-MM-DD_hh-mm> format.\n",
                                                     "\t- If you want to remove this sample entirely, enter 'x'.\n",
                                                     "\t- Or hit [enter] to keep '", min.tm, ", ", max.tm, "'"))
                if(usr.input==""){
                    p1 = ggplot()+
                        geom_line(data = sd.table, 
                                  aes(x=tm(timepoint), y=sd, group=sample), color="gray")+
                        geom_line(data = sd.table %>% filter(tm(timepoint)<=sd_time_of_peak, tm(timepoint)>=sd_time_of_valley), 
                                  aes(x=tm(timepoint), y=sd, group=sample), color="black")+
                        theme_minimal()+
                        facet_wrap(~numb, scales = "free")+
                        labs(x="time", y="worm density") + theme(axis.text = element_blank())
                    suppressMessages(print(p1))
                    target.trimmer = readline(prompt = "RESPONSE NEEDED: Do you want to adjust any of these peaks?\n     If the black part of the line does not end where you think the population maxed out,\n     enter the number of the facet so you can adjust it.\n     If they all look good, just hit [enter].")
                }
            }
        }
        
            
    }
    
    sd.table.traits = full_join(sd.table.traits, sd.table) %>% select(-timepoint, -path.to.scan, -path.to.crop, -crop.coords, -sd) %>% distinct()
    
    sd.table.traits = sd.table.traits %>%
        mutate(hours_to_starve = case_when(is.na(plate) ~ NA,
                                           .default = hours_to_starve))
        
    # Save/return the files
    write.csv(sd.table.traits, file = save.to.file, quote = F, row.names = F)
    return(sd.table.traits)
}

