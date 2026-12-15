library(dplyr)
library(readxl)

#Import Data

#########################
# School level
#########################
dat_all <- data.frame()
for(name in list.files("Datasets/school")){
  dat_check <- read_excel(paste0("Datasets/school/", name))
  which_row <- min(which(!is.na(dat_check[,1])))
#  which_row <- which(dat_check[,1]=="Year")
  if(length(which_row)==0){
    which_row <- 0
  }
  dat_school <- read_excel(paste0("Datasets/school/", name), skip=which_row)
  dat_school$dataset <- name
  if("Year" %in% colnames(dat_school)){
  dat_school$Year_orig <- as.numeric(dat_school$Year)
  dat_school$Year <- dat_school$Year_orig
  } else{
    dat_school$Year <- as.numeric(substr(name, 0, 4))
  }
  # Remove columns that are all NA
  cols <- colnames(dat_school)
  for(col in cols){
    if(mean(is.na(dat_school[,col]))==1){
      dat_school[,col] <- NULL
    }
  }
  # Rename to 2025 data names
  colnames(dat_school)[colnames(dat_school)=="School"] <- "School Name"
  colnames(dat_school)[colnames(dat_school)=="District"] <- "District Name"
  colnames(dat_school)[colnames(dat_school)=="% Advanced"] <- "Percent Advanced"
  colnames(dat_school)[colnames(dat_school)=="% Proficient"] <- "Percent Proficient"
  colnames(dat_school)[colnames(dat_school)=="% Basic"] <- "Percent Basic"
  colnames(dat_school)[colnames(dat_school)=="% Below Basic"] <- "Percent Below Basic"
  
  dat_all <- bind_rows(dat_school, dat_all)
}
dat_all$Percent_Proficient_and_above <- dat_all$`Percent Proficient` + dat_all$`Percent Advanced`
# Some schools have changed names
# Grab the most recent one
dat_schoolnumber <- dat_school %>% select(`School Number`, `School Name`, `District Name`, County) %>% unique()
dat_all <- merge(dat_all, dat_schoolnumber,
                 by="School Number", all.x=T, 
                 suffixes = c("_orig", ""))
dat_all$`School Name`[is.na(dat_all$`School Name`)] <-
  dat_all$`School Name_orig`[is.na(dat_all$`School Name`)]
dat_all$`District Name`[is.na(dat_all$`District Name`)] <-
  dat_all$`District Name_orig`[is.na(dat_all$`District Name`)]
dat_all$`County`[is.na(dat_all$`County`)] <-
  dat_all$`County`[is.na(dat_all$`County`)]
dat_all$County <- toupper(dat_all$County)


#########################
# District level
#########################
dat_all_district <- data.frame()
for(name in list.files("Datasets/district")){
  dat_check <- read_excel(paste0("Datasets/district/", name))
  which_row <- min(which(!is.na(dat_check[,1])))
  #  which_row <- which(dat_check[,1]=="Year")
  if(length(which_row)==0){
    which_row <- 0
  }
  dat_district <- read_excel(paste0("Datasets/district/", name), skip=which_row)
  dat_district$dataset <- name
  if("Year" %in% colnames(dat_district)){
    dat_district$Year_orig <- as.numeric(dat_district$Year)
    dat_district$Year <- dat_district$Year_orig
  } else{
    dat_district$Year <- as.numeric(substr(name, 0, 4))
  }
  # Remove columns that are all NA
  cols <- colnames(dat_district)
  for(col in cols){
    if(mean(is.na(dat_district[,col]))==1){
      dat_district[,col] <- NULL
    }
  }
  # Rename to 2025 data names
  colnames(dat_district)[colnames(dat_district)=="School"] <- "School Name"
  colnames(dat_district)[colnames(dat_district)=="District"] <- "District Name"
  colnames(dat_district)[colnames(dat_district)=="% Advanced"] <- "Percent Advanced"
  colnames(dat_district)[colnames(dat_district)=="% Proficient"] <- "Percent Proficient"
  colnames(dat_district)[colnames(dat_district)=="% Basic"] <- "Percent Basic"
  colnames(dat_district)[colnames(dat_district)=="% Below Basic"] <- "Percent Below Basic"
  
  dat_all_district <- bind_rows(dat_district, dat_all_district)
}
dat_all_district$Percent_Proficient_and_above <- dat_all_district$`Percent Proficient` + dat_all_district$`Percent Advanced`
# Some school districts have changed names. Get most recent one. AUN is unique identifier.
dat_districtnumber <- dat_district %>% select(AUN, `District Name`, County) %>% unique()
dat_all_district <- merge(dat_all_district, dat_districtnumber,
                 by="AUN", all.x=T, 
                 suffixes = c("_orig", ""))
dat_all_district$`District Name`[is.na(dat_all_district$`District Name`)] <-
  dat_all_district$`District Name_orig`[is.na(dat_all_district$`District Name`)]
dat_all_district$`County`[is.na(dat_all_district$`County`)] <-
  dat_all_district$`County`[is.na(dat_all_district$`County`)]
dat_all_district$County <- toupper(dat_all_district$County)


#########################
# state level
#########################
dat_all_state <- data.frame()
for(name in list.files("Datasets/state")){
  dat_check <- read_excel(paste0("Datasets/state/", name))
  # Need different logic here because state level data has comments in the first column
  dat_check[,1][is.na(dat_check[,1])] <- ""
  which_row <- min(which((dat_check %>% pull(1)) %in% c("Year","Subject")))
  #  which_row <- which(dat_check[,1]=="Year")
  if(length(which_row)==0){
    which_row <- 0
  }
  dat_state <- read_excel(paste0("Datasets/state/", name), skip=which_row)
  dat_state$dataset <- name
  if("Year" %in% colnames(dat_state)){
    dat_state$Year_orig <- as.numeric(dat_state$Year)
    dat_state$Year <- dat_state$Year_orig
  } else{
    dat_state$Year <- as.numeric(substr(name, 0, 4))
  }
  # Some grades for state level have leading 0s.
  dat_state$Grade <- gsub("0", "", dat_state$Grade)
  # Remove columns that are all NA
  cols <- colnames(dat_state)
  for(col in cols){
    if(mean(is.na(dat_state[,col]))==1){
      dat_state[,col] <- NULL
    }
  }
  # Rename to 2025 data names
  colnames(dat_state)[colnames(dat_state)=="School"] <- "School Name"
  colnames(dat_state)[colnames(dat_state)=="state"] <- "state Name"
  colnames(dat_state)[colnames(dat_state)=="% Advanced"] <- "Percent Advanced"
  colnames(dat_state)[colnames(dat_state)=="% Proficient"] <- "Percent Proficient"
  colnames(dat_state)[colnames(dat_state)=="% Basic"] <- "Percent Basic"
  colnames(dat_state)[colnames(dat_state)=="% Below Basic"] <- "Percent Below Basic"
  print(dim(dat_all_state))
  dat_all_state <- bind_rows(dat_state, dat_all_state)
}
dat_all_state$Percent_Proficient_and_above <- dat_all_state$`Percent Proficient` + dat_all_state$`Percent Advanced`


SD_choices <- sort(unique(dat_all$`District Name`))

save.image("prepped_app_data.RData")
