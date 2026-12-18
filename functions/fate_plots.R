fate_plots <-function(fate_type, rec_type){
  
  if(fate_type!="fishery"){
    sar_df_fates_fig <-filter(sar_df_fates, fate == fate_type & recovery_location_code %in% rec_type)
    
    # sar by brood year & mean wt
    rel_size <-ggplot(data=sar_df_fates_fig,aes(x=as.factor(brood_year),y=sar*100, fill=as.factor(avg_weight)))+
                 geom_boxplot(outlier.shape = NA)+
                 geom_jitter(pch=21,size=2,width = 0.1,height=0, alpha=0.6)+
                 # geom_point(pch=21,size=2, alpha=0.6)+
                 labs(x = "Brood Year", y = "SAR (%)", fill = "Mean Weight (g)")+
                 # scale_x_discrete(breaks=seq(min(sar_df_fates_fig$brood_year), max(sar_df_fates_fig$brood_year), 2))+
                 theme(axis.text.x = element_text(angle = 45, hjust = 1)) 
    
    # sar by brood year & release month
    rel_month <-ggplot(data=sar_df_fates_fig,aes(x=as.factor(brood_year),y=sar*100, fill=as.factor(first_release_date_month)))+
                  geom_boxplot(outlier.shape = NA)+
                  geom_jitter(pch=21,size=2,width = 0.1,height=0, alpha=0.6)+
                  # geom_point(pch=21,size=2, alpha=0.6)+
                  labs(x = "Brood Year", y = "SAR (%)", fill = "Release Month")+
                  # scale_x_discrete(breaks=seq(min(sar_df_fates_fig$brood_year), max(sar_df_fates_fig$brood_year), 2))+
                  theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability
    
    # sar by release location
    rel_loc <-ggplot(data=sar_df_fates_fig,aes(x=as.factor(brood_year),y=sar*100, fill=as.factor(release_location_code)))+
                geom_boxplot(outlier.shape = NA)+
                geom_jitter(pch=21,size=2,width = 0.1,height=0, alpha=0.6)+
                # geom_point(pch=21,size=2, alpha=0.6)+
                labs(x = "Brood Year", y = "SAR (%)", fill = "Release Site")+
                # scale_x_discrete(breaks=seq(min(sar_df_fates_fig$brood_year), max(sar_df_fates_fig$brood_year), 2))+
                theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability
    
    # sar by release timing (jday)
    rel_jday <-ggplot(data=filter(sar_df_fates, fate == fate_type & recovery_location_code %in% rec_type),aes(x=as.factor(jday),y=sar*100, fill=as.factor(brood_year)))+
                 geom_boxplot(outlier.shape = NA)+
                 geom_jitter(pch=21,size=2,width = 0.1,height=0,alpha=0.75,aes(group=as.factor(brood_year),fill=as.factor(brood_year)))+
                 # geom_point(pch=21,size=2, alpha=0.6)+
                 labs(x = "Julian Day", y = "SAR (%)", fill = "Brood Year")+
                 theme(axis.text.x = element_text(angle = 45, hjust = 1))+ # Angle x-axis labels for readability
                 theme(legend.position = "right")
    return(list(rel_size = rel_size, rel_month = rel_month, rel_loc = rel_loc, rel_jday = rel_jday))
  }
  
  if(fate_type=="fishery"){
    # ##### number_cwt_estimated figures
    # ### commercial vs. treaty vs. sport
    # fleet_fishery <-ggplot(data=fishery_recover_df, aes(x=as.factor(fishery_type),y=sar*100, fill=as.factor(fishery_type)))+
    #   geom_boxplot(outlier.shape = NA)+
    #   geom_jitter(pch=21,size=2,width = 0.2, alpha=0.6)+
    #   labs(x = "Fishery Type", y = "log(number_cwt_estimated)", fill = "Fishery Type")+
    #   scale_y_log10() +
    #   theme(legend.position = "none") +
    #   theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability
    # 
    # ### southern US (oregon vs. wa) vs. BC vs. AK
    # # 1 = AK
    # # 2 = CAN
    # # 3 = WA
    # # 4 = ID
    # # 5 = OR
    # # 6 = CA
    # # 7 = Ocean
    # state_fishery <-ggplot(data=fishery_recover_df, aes(x=as.factor(state_name),y=sar*100, fill=as.factor(state_name)))+
    #   geom_boxplot(outlier.shape = NA)+
    #   geom_jitter(pch=21,size=2,width = 0.2, alpha=0.6)+
    #   labs(x = "State", y = "log(number_cwt_estimated)", fill = "State")+
    #   scale_y_log10() +
    #   theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability
    # 
    ### mainstem vs. trib
    # stem_trib_fishery <-ggplot(data=filter(fishery_recover_df, water_type=="F"), aes(y=as.factor(stem_trib),x=recoveries, fill=as.factor(fishery_type)))+
    stem_trib_fishery <-ggplot(data=filter(fishery_recover_df, water_type=="F"), aes(y=as.factor(stem_trib),x=log(recoveries), fill=as.factor(fishery_type)))+
      geom_boxplot(outlier.shape = NA)+
      geom_jitter(pch=21,size=2,width = 0.2, alpha=0.6)+
      scale_x_log10() +
      # facet_grid(brood_year~.)+
      labs(y = "Fresh Fishery", x = "log(recoveries)", fill = "Fresh Fishery")+
      theme(legend.position = "top") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability

    ### marine location parse
    marine_fishery <-ggplot(data=filter(fishery_recover_df, water_type=="M"), aes(y=as.factor(fishery_short_name),x=log(recoveries), fill=as.factor(fishery_type)))+
      geom_boxplot(outlier.shape = NA)+
      geom_jitter(pch=21,size=2,width = 0.2, alpha=0.6)+
      labs(y = "Marine Fishery", x = "log(recoveries)", fill = "Marine Fishery")+
      # facet_grid(.~state)+
      scale_x_log10()+
      theme(legend.position = "top") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability
    
    ##### SAR figs
    ### commercial vs. treaty vs. sport
    sar_df_fleet <-sar_df %>%
      select(-sar) %>%
      mutate(fishery_type = case_when(
        fishery %in% sport ~ "Sport",
        fishery %in% commercial ~ "Commercial",
        fishery %in% treaty ~ "Treaty",
        fishery %nin% c(sport, commercial, treaty) ~ "Other"
      )) %>%
      mutate(.,fate = case_when(fishery %in% fate_fishery ~ "fishery",
                                fishery %in% fate_hatchery ~ "hatchery",
                                fishery %in% fate_spawngr ~ "spawngr"))%>%
      filter(fate=="fishery")%>%
      aggregate(recoveries ~ species + brood_year + release_location_code + hatchery_location_code + 
                  first_release_date_month + jday + avg_weight + fishery_type + tag_code + releases, 
                data=., FUN=sum)
    
    sar_df_fleet$sar <-sar_df_fleet$recoveries/sar_df_fleet$releases
    
      
    fleet_fishery <-ggplot(data=sar_df_fleet, aes(x=as.factor(fishery_type),y=sar*100, fill=as.factor(fishery_type)))+
      geom_boxplot(outlier.shape = NA)+
      geom_jitter(pch=21,size=2,width = 0.2, alpha=0.6)+
      labs(x = "Fishery Type", y = "SAR (%)", fill = "Fishery Type")+
      # scale_y_log10() +
      theme(legend.position = "none") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability
      
    
    # ### southern US (oregon vs. wa) vs. BC vs. AK
    sar_df_temp <-sar_df 
    sar_df_temp$state <-str_extract(sar_df_temp$recovery_location_code, "^.")
    
    sar_df_state <-sar_df_temp %>%
      select(-sar) %>%
      mutate(fate = case_when(fishery %in% fate_fishery ~ "fishery",
                                fishery %in% fate_hatchery ~ "hatchery",
                                fishery %in% fate_spawngr ~ "spawngr"))%>%
      mutate(state_name = case_when(
        state == "1" ~ "AK",
        state == "2" ~ "CAN",
        state == "3" ~ "WA",
        state == "4" ~ "ID",
        state == "5" ~ "OR",
        state == "6" ~ "CA",
        state == "7" ~ "Ocean")) %>%
      filter(fate=="fishery") %>%
      aggregate(cbind(recoveries,releases) ~ species + brood_year + release_location_code + hatchery_location_code + 
                  first_release_date_month + jday + avg_weight + state_name + tag_code, 
                data=., FUN=sum)
    
    sar_df_state$sar <-sar_df_state$recoveries/sar_df_state$releases
    
    state_fishery <-ggplot(data=sar_df_state, aes(x=as.factor(state_name),y=sar*100, fill=as.factor(avg_weight)))+
      geom_boxplot(outlier.shape = NA)+
      geom_jitter(pch=21,size=2,width = 0.2, alpha=0.6)+
      labs(x = "State", y = "SAR (%)", fill = "Weight")+
      theme(legend.position="top")+
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Angle x-axis labels for readability

    
    ### All-fate tables
    sar_df_temp <-sar_df_hgmp 
    sar_df_temp$state <-str_extract(sar_df_temp$recovery_location_code, "^.")
    
    sar_df_state <-sar_df_temp %>%
      select(-c(sar_total,sar_cwt)) %>%
      mutate(fate = case_when(fishery %in% fate_fishery ~ "fishery",
                              fishery %in% fate_hatchery ~ "hatchery",
                              fishery %in% fate_spawngr ~ "spawngr"))%>%
      mutate(state_name = case_when(
        state == "1" ~ "AK",
        state == "2" ~ "CAN",
        state == "3" ~ "WA",
        state == "4" ~ "ID",
        state == "5" ~ "OR",
        state == "6" ~ "CA",
        state == "7" ~ "Ocean")) %>%
      filter(fate=="fishery") %>%
      aggregate(cbind(number_cwt_estimated,total_released) ~ species + brood_year + fishery + release_stage + sampling_agency + state_name + tag_code, 
                data=., FUN=sum)
    
    sar_df_state$sar <-sar_df_state$number_cwt_estimated/sar_df_state$total_released
    
    sar_df_wa <-filter(sar_df_state, state_name=="WA")
    sar_df_nonwa <-filter(sar_df_state, state_name!="WA")
    
    wa_tab <-sar_df_wa %>%
      select(-sar) %>%
      aggregate(cbind(total_released, number_cwt_estimated) ~ release_stage + brood_year + fishery + sampling_agency, data=., FUN=sum) %>%
      arrange(release_stage, brood_year, fishery, sampling_agency)
    
    wa_tab$sar_perc <-(wa_tab$number_cwt_estimated/wa_tab$total_released)*100
    
    nonwa_tab <-sar_df_nonwa %>%
      select(-sar) %>%
      aggregate(cbind(total_released, number_cwt_estimated) ~ release_stage + brood_year + sampling_agency, data=., FUN=sum) %>%
      arrange(release_stage, sampling_agency, brood_year)
    
    nonwa_tab$sar_perc <-(nonwa_tab$number_cwt_estimated/nonwa_tab$total_released)*100
    
    write.csv(wa_tab, paste0(proj_drive,"outputs/wa_sar_tab_",params$system,".csv"),row.names=FALSE)
    write.csv(nonwa_tab, paste0(proj_drive,"outputs/nonwa_sar_tab_",params$system,".csv"),row.names=FALSE)
    
    return(list(fleet_fishery = fleet_fishery, state_fishery = state_fishery, stem_trib_fishery = stem_trib_fishery, marine_fishery = marine_fishery, wa_tab = wa_tab, nonwa_tab = nonwa_tab))
  }
}
  