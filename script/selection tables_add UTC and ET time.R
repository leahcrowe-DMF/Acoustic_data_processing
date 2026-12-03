library(dplyr);library(lubridate);library(ggplot2)

path<-"./data/Validated_data-03Dec2026"

#read all files in the folder
analysis_files<-as.data.frame(list.files(path))%>%
  dplyr::rename(filename = `list.files(path)`)%>%
  mutate(fullpath = paste0(path,"/",filename))

head(analysis_files)

analysis_files_01_ET<-analysis_files%>%filter(grepl("_01", filename))%>%filter(!grepl("OUT", filename))
#analysis_files_UTC<-analysis_files%>%filter(grepl("OUT", filename)) #already includes both time zones

analysis_files_fixTZ_ls<-split(analysis_files_01_ET, analysis_files_01_ET$filename)
#analysis_files_fixTZ_ls<-split(analysis_files_UTC, analysis_files_UTC$filename) #already includes both time zones

lapply(analysis_files_fixTZ_ls, function(x){ 
  
  #x<-analysis_files_fixTZ_ls$`OUT98_01-9365-all_LFDCS_Mah3-RavenST_JAF.txt`
  print(x$fullpath)
  selection_table<-read.table(x$fullpath, header = T, sep = "\t", quote = "")
  head(selection_table)
  
  print(nrow(selection_table))
  
  selection_table_TZ<-selection_table%>%
    mutate(
      start.time_ET = force_tz(ymd_hms(start.time), tz = "America/New_York"),
      time_zone_ET = format(start.time_ET, format = "%Z"))%>%
    mutate(
      start.time_UTC = with_tz(start.time_ET, tz = "UTC"))%>%
    dplyr::select(Selection, View, Channel, `Begin Time (s)` = Begin.Time..s., `End Time (s)` = End.Time..s., `Low Freq (Hz)` = Low.Freq..Hz., `High Freq (Hz)` = High.Freq..Hz., 
                  Call.type, start.time, start.fractional.second, Duration, Bandwidth, Amplitude, Mahalanobis.distance, start.time_UTC, start.time_ET, time_zone_ET, Call.type.translation, validation, dolphins, comments, tod_bin)
  
  print(nrow(selection_table_TZ))
  
  write.table(selection_table_TZ, paste0("./data/Validated_data-03Dec2026/with_TZ/",x$filename), sep = '\t',
              row.names = F, col.names = T, quote = F)
  
  }
)

###

# files offloaded in local, start in EDT, end in EST
analysis_files_other_ET<-analysis_files%>%filter(!grepl("_01", filename))%>%filter(!grepl("with_TZ", filename))
analysis_files_fix_EDT_EST_ls<-split(analysis_files_other_ET, analysis_files_other_ET$filename)
start_deploy_tz <- "EDT"
end_deploy_tz <- "EST"
ST_TZ <- "America/New_York"

# files offloaded in local, start in EST, end in EDT
analysis_files_other_ET<-analysis_files%>%filter(grepl("CCB19", filename))%>%filter(!grepl("with_TZ", filename))
analysis_files_fix_EDT_EST_ls<-split(analysis_files_other_ET, analysis_files_other_ET$filename)
start_deploy_tz <- "EST"
end_deploy_tz <- "EDT"
ST_TZ <- "America/New_York"


lapply(analysis_files_fix_EDT_EST_ls, function(x){ 
  
  x<-analysis_files_fix_EDT_EST_ls$`CCB19_01-8856-all_LFDCS_Mah3-RavenST_LMC.txt`
  print(x$fullpath)
  selection_table<-read.table(x$fullpath, header = T, sep = "\t", quote = "")
  print(head(selection_table))
  
  print(nrow(selection_table))
  
  if (start_deploy_tz == "EDT" & end_deploy_tz == "EST" & ST_TZ == "America/New_York"){
    
    selection_table$start.time<-force_tz(ymd_hms(selection_table$start.time), tz = "UTC") # not actually UTC, but need to allow all detections to stay from LFDCS
    print(head(selection_table$start.time))
    
    selection_table<-selection_table%>%
      mutate(start.time2 = start.time)%>% # keep original for reference
      mutate(start.time = start.time + 3600*4)%>% # manually force to ET (minus 1 hr) and then subtract 4 hours
      dplyr::select(-start.time2)
    
    ST_TZ = "UTC"
    print(ST_TZ)
  } else {
    selection_table$start.time<-force_tz(ymd_hms(selection_table$start.time), tz = ST_TZ)
    print(ST_TZ)
  }
  
  selection_table_TZ<-selection_table%>%
    mutate(start_deploy = ymd_hms(start_deploy))%>%
    mutate(
      start.time_UTC = with_tz(start.time, tz = "UTC"),
      start.time_ET = with_tz(start.time_UTC, tz = "America/New_York"), # start.time_ET should be the same as start.time
      time_zone_ET = format(start.time_ET, format = "%Z"))%>%
    mutate(`Begin Time (s)` = as.numeric(start.time_ET - start_deploy, units="secs") + start.fractional.second,
           `End Time (s)` = as.numeric(`Begin Time (s)` + Duration, units="secs"))%>%
    mutate(
      start.time_UTC = with_tz(start.time_ET, tz = "UTC"))%>%
    dplyr::select(Selection, View, Channel, `Begin Time (s)` = Begin.Time..s., `End Time (s)` = End.Time..s., `Low Freq (Hz)` = Low.Freq..Hz., `High Freq (Hz)` = High.Freq..Hz., 
                  Call.type, start.time, start.fractional.second, Duration, Bandwidth, Amplitude, Mahalanobis.distance, start.time_UTC, start.time_ET, time_zone_ET, Call.type.translation, validation, dolphins, comments, tod_bin)
  
  
  head(selection_table_TZ)
  tail( selection_table_TZ)
  print(nrow(selection_table_TZ))
  
  
  #output start.time appears to be in UTC *Leah not completely following why right now, but this was a copy paste of code from LFDCS_to_Raven.R
  write.table(selection_table_TZ, paste0("./data/Validated_data-03Dec2026/with_TZ/",x$filename), sep = '\t',
              row.names = F, col.names = T, quote = F)
  
})

