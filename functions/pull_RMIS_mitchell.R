pull_RMIS_mitchell <-function(){
  ##############################
  ##### [LOCATION]
  loc_all <-rmisr::get_location(token = token)

  ##############################
  ##### [RELEASES] Pull in RMIS release data
  rel_h      <-list()
  
  for(h in 1:length(hatcheries)){
    rel_h[[h]] <-rmisr::get_release(token = token,
                                    hatchery_location_code = hatcheries[h])
  }
  names(rel_h) <-hatcheries
  rel_dat       <-map_df(rel_h, ~as.data.frame(.))
  
  cols_to_fix <- c("cwt_1st_mark_count", "cwt_2nd_mark_count", "non_cwt_1st_mark_count", "non_cwt_2nd_mark_count")
  rel_dat[cols_to_fix][is.na(rel_dat[cols_to_fix])] <- 0
  rel_dat$cwt_released         <-rel_dat$cwt_1st_mark_count +
                                   rel_dat$cwt_2nd_mark_count
  rel_dat$non_cwt_released <-rel_dat$non_cwt_1st_mark_count +
                             rel_dat$non_cwt_2nd_mark_count    
  rel_dat$total_released <-rel_dat$cwt_1st_mark_count +
                           rel_dat$cwt_2nd_mark_count +
                           rel_dat$non_cwt_1st_mark_count +
                           rel_dat$non_cwt_2nd_mark_count    
  
  ### Calculate CWT tag rate
  rel_dat_total <-rel_dat %>%  
    filter(brood_year >= params$yr_start & brood_year <=params$yr_end) %>%
    mutate(avg_weight = ifelse(avg_weight < 5, round(avg_weight),round(avg_weight, digits = -1))) %>%
    mutate(first_release_date = make_date(first_release_date_year, first_release_date_month, first_release_date_day)) %>%
    mutate(jday = yday(first_release_date)) %>%
    aggregate(cbind(cwt_released,non_cwt_released,total_released) ~ species + brood_year + release_location_code + hatchery_location_code + stock_location_code +
              first_release_date_month + tag_code_or_release_id + jday + avg_weight,
              data=., FUN=sum) %>%
    rename(tag_code = tag_code_or_release_id)
  
  rel_dat_CWT <-rel_dat_total %>%
    select(species,brood_year,hatchery_location_code,first_release_date_month,tag_code,cwt_released) %>%
    filter(!grepl("!",tag_code))
  
  tag_rate <-rel_dat_total %>%
    aggregate(cbind(cwt_released)~species + brood_year + hatchery_location_code + first_release_date_month + tag_code,
              data=., FUN=sum) %>%
    filter(!grepl("!",tag_code))
  
  untag_rate <-rel_dat_total %>%
    aggregate(cbind(total_released)~species + brood_year + hatchery_location_code + first_release_date_month,
              data=., FUN=sum)

  tag_untag       <-tag_rate %>% left_join(., untag_rate, by=c("species","brood_year","hatchery_location_code","first_release_date_month"))
  tag_untag$tag_rate <-tag_untag$cwt_released/tag_untag$total_released
  tag_rate_df       <-tag_untag %>% left_join(., rel_dat_CWT, by=c("species","brood_year","hatchery_location_code","first_release_date_month", "tag_code", "cwt_released"))
  
  
  ### Filter out untagged fish, create jday, round avg_weight, and aggregate based on specified groupings
  rel_agg <-rel_dat %>% filter(!grepl("!",tag_code_or_release_id)) %>%
    mutate(avg_weight = ifelse(avg_weight < 5, round(avg_weight),round(avg_weight, digits = -1))) %>%
    mutate(first_release_date = make_date(first_release_date_year, first_release_date_month, first_release_date_day)) %>%
    mutate(jday = yday(first_release_date)) %>%
    aggregate(cwt_released ~ species + brood_year + release_location_code + hatchery_location_code + stock_location_code +
                first_release_date_month + tag_code_or_release_id + jday + avg_weight,
              data=., FUN=sum) %>%
    rename(tag_code = tag_code_or_release_id)

  
  ### TRUE needed to run .qmd; "true" needed for quarto_render
  if(params$yr_trim==TRUE){rel_agg <-filter(rel_agg, brood_year %in% seq(params$yr_start,params$yr_end,1))}
  # if(params$smolt==TRUE){rel_agg <-filter(rel_agg,release_stage_assigned=="smolt")}
  # if(params$yr_trim=="true"){rel_agg <-filter(rel_agg, brood_year %in% seq(params$yr_start,params$yr_end,1))}
  # if(params$smolt=="true"){rel_agg <-filter(rel_agg,release_stage_assigned=="smolt")}
  
  ##############################
  ##### [RETURNS] Pull in WDFW FishBooks return data
  # use the tag codes from the release query to grab recoveries; pull capped at 500k records
  rel_agg_cwt <-unique(rel_agg$tag_code)
  rec_cwt     <-list()
  
  for(t in 1:length(rel_agg_cwt)){
    rec_cwt[[t]] <-rmisr::get_recovery(token = token, tag_code = rel_agg_cwt[[t]])
  }
  names(rec_cwt) <-rel_agg_cwt
  
  rec_cwt_df <-rec_cwt %>% map_df(., ~as.data.frame(.)) %>%  
    mutate(recovery_date = make_date(recovery_date_year, recovery_date_month, recovery_date_day)) %>%
    mutate(jday_rec = yday(recovery_date)) %>%
    left_join(., rel_agg[,c("brood_year","tag_code")], by = "tag_code")
  
  rec_cwt_df$age <-rec_cwt_df$recovery_date_year-rec_cwt_df$brood_year
  
  rec_join <-rec_cwt_df %>% filter(., age >= params$adult_age) %>%
    # filter(., !is.na(length)) %>%
    # aggregate(number_cwt_estimated ~ species + recovery_location_code + fishery + gear + tag_code + length, data=., FUN=sum)
    aggregate(number_cwt_estimated ~ species + recovery_location_code + fishery + gear + tag_code, data=., FUN=sum)
  
  
  ##############################
  ###### [CatchSample] (exp)
  # cs <-get_catchsample(token=token,
  #                      catch_year=2021,
  #                      species=params$sp)
  
  
  ########################## Join Release & Return Data for SAR ##########################
  ##### [CREATE SAR_DF]
  # even if release_location_code is the same across recoveries, cwt_released gets multi-counted if you dont distinguish separate SAR calculations for tag_code
  sar_df_pull <-rel_agg %>%
    left_join(., rec_join[,c("tag_code","number_cwt_estimated","recovery_location_code","fishery","gear")], by = "tag_code") %>%
    aggregate(cbind(cwt_released, number_cwt_estimated) ~ species + brood_year + release_location_code + hatchery_location_code +
                first_release_date_month + jday + avg_weight + tag_code +
                recovery_location_code + fishery + gear,
              data=., FUN=sum) %>%
    left_join(., tag_rate_df[,c("tag_code", "tag_rate","total_released")], by="tag_code")
  
  sar_df_pull$sar_cwt             <-sar_df_pull$number_cwt_estimated/sar_df_pull$cwt_released
  sar_df_pull$number_cwt_expanded <-sar_df_pull$number_cwt_estimated/sar_df_pull$tag_rate 
  sar_df_pull$sar_total           <-sar_df_pull$number_cwt_expanded/sar_df_pull$total_released
  
  return(list(sar_df_pull=sar_df_pull, loc_all=loc_all, tag_rate_df=tag_rate_df))
  
  print("got RMIS data")
}
