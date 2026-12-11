library(MBNMAtime)
library(readxl)

list.files("data/")

# making the data
df = read_xlsx("data/1. Primary Outcomes & Side Effects.xlsx", na = "*")
df$SD_time7_pain_standardized = df$SD_time_pain7_standardized
df$m_time7_pain_standardized = df$m_time_pain7_standardized
for(i in 1:nrow(df)){
  if (i == 1){
    study_id = df$study_ID[i]
    n = df$total_sample_size[i]
  }else{
    if (!is.na(df$study_ID[i])){
      study_id = df$study_ID[i]
      n = df$total_sample_size[i]
    }
  }
  df$study_ID[i] = study_id
  df$total_sample_size[i] = n
}
# timepoints
list_timepoints_pain = list()
df_timepoints = df[,c("study_ID", "m_time1_pain_standardized","m_time2_pain_standardized",
                      "m_time3_pain_standardized","m_time4_pain_standardized","m_time5_pain_standardized",
                      "m_time6_pain_standardized","m_time7_pain_standardized","m_time8_pain_standardized",
                      "m_time9_pain_standardized","m_time10_pain_standardized","m_time11_pain_standardized",
                      "m_time12_pain_standardized","m_time13_pain_standardized","m_time14_pain_standardized",
                      "m_time15_pain_standardized", "m_time16_pain_standardized", "m_time17_pain_standardized",
                      "m_time18_pain_standardized","m_time19_pain_standardized")]
for (study_id in unique(df_timepoints$study_ID)){
  rel_df = df_timepoints[which(df_timepoints$study_ID==study_id),]
  timepoints = c(0,which(!is.na(rel_df[1,2:ncol(df_timepoints)])))
  list_timepoints_pain[[study_id]] = timepoints
  for (timepoint in timepoints){
    if(timepoint==0){
      next
    }else{
      if (sum(!is.na(rel_df[,paste("m_time", timepoint, "_pain_standardized", sep="")]))!=nrow(rel_df)){
        print(paste("s:", study_id, "t:", timepoint))
      }
    }
  }
}
# Combine arms, 
# 13a, 13b, 12 are crossover trials whose arms should be combined... (no problem in the other crossover trials)
combine_groups_mean = function(n1, m1, n2, m2){
  return((n1*m1+n2*m2)/(n1+n2))
}
combine_groups_sd = function(n1,  m1, n2, m2, sd1, sd2){
  return(sqrt(((n1-1)*sd1**2+(n2-1)*sd2**2+(n1*n2)/(n1+n2)*(m1**2+m2**2-2*m1*m2))/(n1+n2-1)))
}
# duplicate treatments
# make dose conversion csvs ----
# some studies have multiple times KET because of these are the lower and upper limits of the conversion ranges (studies: 2,7,14b)
# create 3 data fames, one with middle of range for ketamine IV values, one with bottom one with top

# find relevant indices
View(df[,c("study_ID", "agent", "cumulative_dose_IV_equivalent", "agent_combination", "route_of_administration_agent")])
# study 2: indices 4l, 5h (middle: 1.1025), 6l, 7h  (middle: 2.205), 8l, 9h (middle:4.41)
# study 7: 31l, 32h (middle: 5.61), 33l, 34h (middle: 5.61)
# study 14b: 54l, 55h (middle: 1.8)
dftemp = df
dftemp[c(4,6,8,31,33,54),"cumulative_dose_IV_equivalent"] = c(1.1025,2.205,4.41,5.61,5.61,1.8)
df_middle = dftemp[c(1:4,6,8,10:31,33,35:54,56:61),]
df_low = df[c(1:4,6,8,10:31,33,35:54,56:61),]
df_high = df[c(1:3, 5, 7, 9:30, 32, 34:53,55:61),]

#write.csv(df_middle, "data/data_derivations/Primary_middleDoseConversion.csv")
#write.csv(df_low, "data/data_derivations/Primary_lowDoseConversion.csv")
#write.csv(df_high, "data/data_derivations/Primary_highDoseConversion.csv")