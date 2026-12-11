library(readxl)
library(meta)

# side effects ----
df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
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
ae_mat = cbind(df$study_ID, df$author, df$agent, df$cumulative_dose_IV_equivalent, df$all_ae,
               round(df$all_ae/df$n_all_ae,2)) # studies 2, 7, 13, 15, 17
ae_mat = ae_mat[which(!is.na(ae_mat[,5])),]
## rare outcomes MA ----
df = df[which((df$study_ID%in%c("2","13", "15", "17"))),] # drop 7 because not placebo
# -> the NMA analysis would have included one more study.
l_dup = list()
for (studyID in unique(df$study_ID)){
  abc = df$agent[which(df$study_ID==studyID)]
  if (sum(duplicated(abc))>0){
    l_dup[[studyID]] = unique(abc[which(duplicated(abc))])
  }else{
    next
  }
}
treat = vector()
all_ae = vector()
n_all_ae = vector()
studlab = vector()
for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  if (studyID%in%names(l_dup)){
    duplicatedAgents = l_dup[[studyID]]
    otherAgents = setdiff(unique(rel_df$agent), duplicatedAgents)
    for (agent in duplicatedAgents){
      treat = c(treat, agent)
      all_ae = c(all_ae, sum(rel_df$all_ae[which(rel_df$agent==agent)]))
      n_all_ae = c(n_all_ae, sum(rel_df$n_all_ae[which(rel_df$agent==agent)]))
      studlab = c(studlab, studyID)
    }
    for (agent in otherAgents){
      treat = c(treat, agent)
      all_ae = c(all_ae, rel_df$all_ae[which(rel_df$agent==agent)])
      n_all_ae = c(n_all_ae, rel_df$n_all_ae[which(rel_df$agent==agent)])
      studlab = c(studlab, studyID)
    }
  }else{
    agents = rel_df$agent
    for (agent in agents){
      treat = c(treat, agent)
      all_ae = c(all_ae, rel_df$all_ae[which(rel_df$agent==agent)])
      n_all_ae = c(n_all_ae, rel_df$n_all_ae[which(rel_df$agent==agent)])
      studlab = c(studlab, studyID)
    }
  }
}
data_ae = data.frame(studlab=studlab, treat=treat, r=all_ae, n=n_all_ae)
data_ae = data_ae[which(data_ae$treat%in%c("ketamine", "pain-inactive & psycho-inactive")),]

i = 1
for (studyID in unique(data_ae$studlab)){
  rel_df = data_ae[which(data_ae$studlab==studyID),]
  if (i==1){
    data_ae_meta = c(studyID, rel_df$r[which(rel_df$treat=="ketamine")],
                     rel_df$n[which(rel_df$treat=="ketamine")],
                     rel_df$r[which(rel_df$treat=="pain-inactive & psycho-inactive")],
                     rel_df$n[which(rel_df$treat=="pain-inactive & psycho-inactive")])
    
    i = 2
    next
  }else{
    data_ae_meta = rbind(data_ae_meta,
                         c(studyID, rel_df$r[which(rel_df$treat=="ketamine")],
                           rel_df$n[which(rel_df$treat=="ketamine")],
                           rel_df$r[which(rel_df$treat=="pain-inactive & psycho-inactive")],
                           rel_df$n[which(rel_df$treat=="pain-inactive & psycho-inactive")]))
  }
}
library(meta)
data_ae_meta = data.frame(studlab = data_ae_meta[,1], rket = as.numeric(data_ae_meta[,2]),
                          nket = as.numeric(data_ae_meta[,3]), rplac = as.numeric(data_ae_meta[,4]),
                          nplac=as.numeric(data_ae_meta[,5]))
mh_res <- metabin(
  event.e = rket, n.e = nket,      
  event.c = rplac, n.c = nplac,     
  studlab = studlab,
  data = data_ae_meta,
  sm = "RD",              
  method = "MH",          
  incr = 0,               
  MH.exact = TRUE,
  common=T,
  random=T
)
#saveRDS(mh_res, "results/AE_rareMA_RD.rds")
forest(mh_res) 



#
list.files("data/")
df = read_xlsx("data/2. Secondary Outcomes.xlsx", na = "*")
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

# QOL ----
colnames(df)[grepl("qol", colnames(df))]
timepoints = colnames(df)[which(grepl("m_qol_physical", colnames(df)))]
## Timepoint plot ----
x_coords = vector() # timepoints
y_coords = vector() # studies
for (i in 1:length(unique(df$study_ID))){
  study_ID = unique(df$study_ID)[i]
  rel_df = df[which(df$study_ID==study_ID),timepoints]
  a = which(!is.na(rel_df[1,]))
  x_coords = c(x_coords, a)
  y_coords = c(y_coords, rep(i, length(a)))
}
dat <- data.frame(x = x_coords, y = y_coords)
ggplot(data = dat, aes(x = x, y = y)) +
  geom_point(color = "blue", size = 3) + 
  scale_x_continuous(breaks = 1:19, labels = c("1d", "2d", "3d", "4d", "5d", "6d",
                                               "1w", "2w", "3w", "4w", "5w", "6w",
                                               "7w", "8w", "9w", "10w", "11w", "12w",
                                               ">24w")) +
  scale_y_continuous(breaks = 1:18, labels = c("1", "2", "3", "4", "5", "6",
                                               "7", "8", "9", "10", "11", "12",
                                               "13", "14a", "14b", "15", "16", "17")) +
  geom_vline(xintercept = 6.5) +
  geom_vline(xintercept = 18.5) +
  coord_cartesian(xlim = c(1, 19), ylim = c(1, 18)) +
  labs(dictionary = c(x = "Timepoints", y = "Studies")) +
  theme_light()
# mental
timepoints = colnames(df)[which(grepl("m_qol_mental", colnames(df)))]
# Timepoint plot
x_coords = vector() # timepoints
y_coords = vector() # studies
for (i in 1:length(unique(df$study_ID))){
  study_ID = unique(df$study_ID)[i]
  rel_df = df[which(df$study_ID==study_ID),timepoints]
  a = which(!is.na(rel_df[1,]))
  x_coords = c(x_coords, a)
  y_coords = c(y_coords, rep(i, length(a)))
}
dat <- data.frame(x = x_coords, y = y_coords)
ggplot(data = dat, aes(x = x, y = y)) +
  geom_point(color = "blue", size = 3) + 
  scale_x_continuous(breaks = 1:19, labels = c("1d", "2d", "3d", "4d", "5d", "6d",
                                               "1w", "2w", "3w", "4w", "5w", "6w",
                                               "7w", "8w", "9w", "10w", "11w", "12w",
                                               ">24w")) +
  scale_y_continuous(breaks = 1:18, labels = c("1", "2", "3", "4", "5", "6",
                                               "7", "8", "9", "10", "11", "12",
                                               "13", "14a", "14b", "15", "16", "17")) +
  geom_vline(xintercept = 6.5) +
  geom_vline(xintercept = 18.5) +
  coord_cartesian(xlim = c(1, 19), ylim = c(1, 18)) +
  labs(dictionary = c(x = "Timepoints", y = "Studies")) +
  theme_light()

## descriptive analysis ----
# for both mental and physical QoL only studies 13 (timepoint 13 w) and 6 (timepoint 2w) give numbers
data_qol_phys = df[which(df$study_ID%in%c("6","13")), c("study_ID", "agent", "cumulative_dose_IV_equivalent",
                                                   "qol_sample_size_time8", "qol_sample_size_time11",
                                                   "m_qol_physical_health8", "sd_qol_physical_health8",
                                                   "m_qol_physical_health11", "sd_qol_physical_health11",
                                                   "m_baseline_qol_physical_health")]

data_qol_ment = df[which(df$study_ID%in%c("6","13")), c("study_ID", "agent", "cumulative_dose_IV_equivalent",
                                                        "qol_sample_size_time8", "qol_sample_size_time11",
                                                        "m_qol_mental_health8", "sd_qol_mental_health8",
                                                        "m_qol_mental_health11", "sd_qol_mental_health11",
                                                        "m_baseline_qol_mental_health")]
# huge discrepancies between sds of pickering vs sds of el derh
# in both cases: el derh shows large improvement in QoL (2 weeks) with both pain active strong and ketamine vs 
# placebo (ketamine not more effective than pain active strong), pickering shows no improvement in 
# QoL of ketamine vs placebo (Pickering 5 weeks). In el Derh the dose goes cumulatively up for ketamine.
# However, it seems like data is insufficient here -> Michelle

# pain interference ----
library(ggplot2)
library(readxl)
df = read_xlsx("data/2. Secondary Outcomes.xlsx", na = "*")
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

colnames(df)[grepl("interference", colnames(df))]
timepoints = colnames(df)[which(grepl("pain_interference", colnames(df)))]
timepoints = timepoints[which(grepl("m_time", timepoints))]
# Study 6 does on-treatment measurements. We only use the 1.5 dose arm whose measurements are post-treatment
# For the active comparator it's the same thing
df[which(df$study_ID==6), c("agent", "cumulative_dose_IV_equivalent", "comparator_cumulative_dose")]
ind.ket.6 = (df$study_ID==6)&(df$agent=="ketamine")&(!df$cumulative_dose_IV_equivalent==1.5)
ind.comp.6 = (df$study_ID==6)&(df$agent=="pain-active (strong) & psycho-inactive")&(!df$comparator_cumulative_dose=="15 mg/kg")
df = df[-which(ind.ket.6|ind.comp.6),]

## Timepoint plot ----
x_coords = vector() # timepoints
y_coords = vector() # studies
for (i in 1:length(unique(df$study_ID))){
  study_ID = unique(df$study_ID)[i]
  rel_df = df[which(df$study_ID==study_ID),timepoints]
  a = which(!is.na(rel_df[1,]))
  x_coords = c(x_coords, a)
  y_coords = c(y_coords, rep(i, length(a)))
}
dat <- data.frame(x = x_coords, y = y_coords)
timeplot_interference = ggplot(data = dat, aes(x = x, y = y)) +
  geom_point(color = "blue", size = 3) + 
  scale_x_continuous(breaks = 1:19, labels = c("1d", "2d", "3d", "4d", "5d", "6d",
                                               "2w", "3w", "4w", "5w", "6w", "7w",
                                               "8w", "9w", "10w", "11w", "12w", "13w",
                                               ">24w")) +
  scale_y_continuous(breaks = 1:18, labels = c("1", "2", "3", "4", "5", "6",
                                               "7", "8", "9", "10", "11", "12",
                                               "13", "14a", "14b", "15", "16", "17")) +
  geom_vline(xintercept = 6.5) +
  geom_vline(xintercept = 18.5) +
  coord_cartesian(xlim = c(1, 19), ylim = c(1, 18)) +
  labs(dictionary = c(x = "Timepoints", y = "Studies")) +
  theme_light()
timeplot_interference
#ggsave("figsSwv/timeplot_interference.jpeg", plot=timeplot_interference, device = "jpeg")

## prepare data ----
list_timepoints_interference = list()
df_timepoints = df[,c("study_ID", timepoints)]
for (study_id in unique(df_timepoints$study_ID)){
  rel_df = df_timepoints[which(df_timepoints$study_ID==study_id),]
  timepoints = c(0,which(!is.na(rel_df[1,2:ncol(df_timepoints)])))
  list_timepoints_interference[[study_id]] = timepoints
  for (timepoint in timepoints){
    if(timepoint==0){
      next
    }else{
      if (sum(!is.na(rel_df[,paste("m_time", timepoint, "_pain_interference", sep="")]))!=nrow(rel_df)){
        print(paste("s:", study_id, "t:", timepoint))
      }
    }
  }
}

for (study_id in unique(df_timepoints$study_ID)){
  rel_df = df_timepoints[which(df_timepoints$study_ID==study_id),]
  timepoints = c(0,which(!is.na(rel_df[1,2:ncol(df_timepoints)])))
  list_timepoints_interference[[study_id]] = timepoints
  for (timepoint in timepoints){
    if(timepoint==0){
      next
    }else{
      if (sum(!is.na(rel_df[,paste("m_time", timepoint, "_pain_interference", sep="")]))!=nrow(rel_df)){
        print(paste("s:", study_id, "t:", timepoint))
      }
    }
  }
}
# nothing!
df = df[which(df$study_ID%in%c("3", "4", "6", "12")),]

combine_groups_mean = function(n1, m1, n2, m2){
  return((n1*m1+n2*m2)/(n1+n2))
}
combine_groups_sd = function(n1,  m1, n2, m2, sd1, sd2){
  return(sqrt(((n1-1)*sd1**2+(n2-1)*sd2**2+(n1*n2)/(n1+n2)*(m1**2+m2**2-2*m1*m2))/(n1+n2-1)))
}
# duplicate treatments
l_dup = list()
for (studyID in unique(df$study_ID)){
  abc = df$agent[which(df$study_ID==studyID)]
  if (sum(duplicated(abc))>0){
    l_dup[[studyID]] = unique(abc[which(duplicated(abc))])
  }else{
    next
  }
}
time = vector()
study = vector()
treatment = vector()
n = vector()
mu = vector()
sd = vector()
for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  rel_times = list_timepoints_interference[[studyID]]
  
  if (studyID%in%names(l_dup)){
    duplicatedAgents = l_dup[[studyID]]
    otherAgents = setdiff(unique(rel_df$agent), duplicatedAgents)
    for (i in 1:length(duplicatedAgents)){
      duplicatedAgent = duplicatedAgents[i]
      agent = duplicatedAgent
      df_agent = rel_df[which(rel_df$agent==duplicatedAgent),]
      for (timepoint in rel_times){
        for (j in 1:(nrow(df_agent)-1)){
          if (j == 1){
            if (timepoint == 0){
              comb_mu = combine_groups_mean(df_agent[j,"PI_sample_size_time_baseline"][[1]],
                                            df_agent[j,"m_baseline_pain_interference"][[1]],
                                            df_agent[j+1,"PI_sample_size_time_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_interference"][[1]])
              comb_sd = combine_groups_sd(df_agent[j,"PI_sample_size_time_baseline"][[1]],
                                          df_agent[j,"m_baseline_pain_interference"][[1]],
                                          df_agent[j+1,"PI_sample_size_time_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_interference"][[1]],
                                          df_agent[j,"sd_baseline_pain_interference"][[1]],
                                          df_agent[j+1,"sd_baseline_pain_interference"][[1]])
              comb_n = df_agent[j,"PI_sample_size_time_baseline"][[1]] +
                df_agent[j+1,"PI_sample_size_time_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(df_agent[j,paste("PI_sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j,paste("m_time",timepoint,"_pain_interference", sep="")][[1]],
                                            df_agent[j+1,paste("PI_sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_interference", sep="")][[1]])
              comb_sd = combine_groups_sd(df_agent[j,paste("PI_sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j,paste("m_time",timepoint,"_pain_interference", sep="")][[1]],
                                          df_agent[j+1,paste("PI_sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_interference", sep="")][[1]],
                                          df_agent[j,paste("sd_time",timepoint,"_pain_interference", sep="")][[1]],
                                          df_agent[j+1,paste("sd_time",timepoint,"_pain_interference", sep="")][[1]])
              comb_n = df_agent[j,paste("PI_sample_size_time",timepoint, sep="")][[1]] +
                df_agent[j+1,paste("PI_sample_size_time",timepoint, sep="")][[1]]
            }
          }else{
            if (timepoint==0){
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,"PI_sample_size_time_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_interference"][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,"PI_sample_size_time_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_interference"][[1]],
                                          comb_sd,
                                          df_agent[j+1,"sd_baseline_pain_interference"][[1]])
              comb_n = comb_n + df_agent[j+1,"PI_sample_size_time_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,paste("PI_sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_interference", sep="")][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,paste("PI_sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_interference", sep="")][[1]],
                                          comb_sd,
                                          df_agent[j+1,paste("sd_time",timepoint,"_pain_interference", sep="")][[1]])
              comb_n = comb_n + df_agent[j+1,paste("PI_sample_size_time",timepoint, sep="")][[1]]
            }
          }
        }
        mu = c(mu, comb_mu)
        sd = c(sd, comb_sd)
        n = c(n, comb_n)
        study = c(study, studyID)
        treatment = c(treatment, agent)
        time = c(time, timepoint)
      }
    }
    if (length(otherAgents)>0){
      for (i in 1:length(otherAgents)){
        agent = otherAgents[i]
        df_agent = rel_df[which(rel_df$agent==agent),]
        for (timepoint in rel_times){
          if (timepoint==0){
            mu = c(mu, df_agent[,"m_baseline_pain_interference"][[1]])
            sd = c(sd, df_agent[,"sd_baseline_pain_interference"][[1]])
            n = c(n, df_agent[,"PI_sample_size_time_baseline"][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }else{
            mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_interference", sep="")][[1]])
            sd = c(sd, df_agent[,paste("sd_time",timepoint,"_pain_interference", sep="")][[1]])
            n = c(n, df_agent[,paste("PI_sample_size_time",timepoint, sep="")][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }
          
        }
      }
    }else{
      next
    }
  }else{ # no duplicate treatments in study
    agents = unique(rel_df$agent)
    for (agent in agents){
      df_agent = rel_df[which(rel_df$agent==agent),]
      for (timepoint in rel_times){
        if (timepoint==0){
          mu = c(mu, df_agent[,"m_baseline_pain_interference"][[1]])
          sd = c(sd, df_agent[,"sd_baseline_pain_interference"][[1]])
          n = c(n, df_agent[,"PI_sample_size_time_baseline"][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }else{
          mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_interference", sep="")][[1]])
          sd = c(sd, df_agent[,paste("sd_time",timepoint,"_pain_interference", sep="")][[1]])
          n = c(n, df_agent[,paste("PI_sample_size_time",timepoint, sep="")][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }
      }
    }
  }
}
data = data.frame(studyID = study, time = time, treatment = treatment,
                  y = as.vector(mu), sd = as.vector(sd), n = as.vector(n))

treatment_name = vector(length=nrow(data))
treatment_name[which(data$treatment%in%c("ketamine"))] = "KET"
treatment_name[which(data$treatment%in%c("ketamine high dose"))] = "KET high"
treatment_name[which(data$treatment%in%c("pain-active (strong) & psycho-inactive"))] = "P:AS PSY:I"
treatment_name[which(data$treatment%in%c("pain-active (weak) & psycho-inactive"))] = "P:AW PSY:I"
treatment_name[which(data$treatment%in%c("pain-inactive & psycho-active"))] = "P:I PSY:A"
treatment_name[which(data$treatment%in%c("pain-inactive & psycho-inactive"))] = "P:I PSY:I"
data$treatment = treatment_name
# recode time
data$time[which(data$time==10)] = 31
data$time[which(data$time==17)] = 80
data$time[which(data$time==7)] = 10
data$time[which(data$time==8)] = 17
data$time[which(data$time==9)] = 24
data$time[which(data$time==11)] = 38
data$time[which(data$time==12)] = 45
data$time[which(data$time==13)] = 52
data$time[which(data$time==14)] = 59
data$time[which(data$time==15)] = 66
data$time[which(data$time==16)] = 73
data$time[which(data$time==18)] = 87
data$time[which(data$time==19)] = 170


## raw data plots ----
se_md = function(sd1, sd2, n1, n2){sqrt((sd1**2)/n1+(sd2**2)/n2)}
tcol = vector()
mdcol = vector()
contrastcol = vector()
scol = vector()
secol = vector()

treatments = unique(data$treatment)
for (i in 1:(length(treatments)-1)){
  for (j in (i+1):length(treatments)){
    treat1 = treatments[i]
    treat2 = treatments[j]
    for (study in unique(data$studyID)){
      rel_data = data[which(data$studyID==study),]
      if ((treat1 %in% rel_data$treatment)&&(treat2 %in% rel_data$treatment)){
        for (time in unique(rel_data$time)){
          rel_data2 = rel_data[which(rel_data$time==time),]
          md = rel_data2$y[which(rel_data2$treatment==treat1)]-
            rel_data2$y[which(rel_data2$treatment==treat2)]
          se = se_md(rel_data2$sd[which(rel_data2$treatment==treat1)],
                     rel_data2$sd[which(rel_data2$treatment==treat2)],
                     rel_data2$n[which(rel_data2$treatment==treat1)],
                     rel_data2$n[which(rel_data2$treatment==treat2)])
          t = time
          contrast = paste(treat1, treat2, sep=" vs ")
          s = study
          mdcol = c(mdcol, md)
          secol = c(secol, se)
          contrastcol = c(contrastcol, contrast)
          scol = c(scol, s)
          tcol = c(tcol, t)
        }
      }
    }
  }
}
abc = data.frame(study_id = scol, contrast = contrastcol, time = tcol, md = mdcol, se=secol)
abc$md[which(abc$contrast=="P:I PSY:I vs KET high")] = -1*abc$md[which(abc$contrast=="P:I PSY:I vs KET high")]
abc$contrast[which(abc$contrast=="P:I PSY:I vs KET high")] = "KET high vs P:I PSY:I"
abc$md[which(abc$contrast=="P:I PSY:I vs P:AW PSY:I")] = -1*abc$md[which(abc$contrast=="P:I PSY:I vs P:AW PSY:I")]
abc$contrast[which(abc$contrast=="P:I PSY:I vs P:AW PSY:I")] = "P:AW PSY:I vs P:I PSY:I"
abc$md[which(abc$contrast=="P:I PSY:I vs P:AS PSY:I")] = -1*abc$md[which(abc$contrast=="P:I PSY:I vs P:AS PSY:I")]
abc$contrast[which(abc$contrast=="P:I PSY:I vs P:AS PSY:I")] = "P:AS PSY:I vs P:I PSY:I"
abc$md[which(abc$contrast=="P:I PSY:I vs KET")] = -1*abc$md[which(abc$contrast=="P:I PSY:I vs KET")]
abc$contrast[which(abc$contrast=="P:I PSY:I vs KET")] = "KET vs P:I PSY:I"
abc$md[which(abc$contrast=="P:AW PSY:I vs P:AS PSY:I")] = -1*abc$md[which(abc$contrast=="P:AW PSY:I vs P:AS PSY:I")]
abc$contrast[which(abc$contrast=="P:AW PSY:I vs P:AS PSY:I")] = "P:AS PSY:I vs P:AW PSY:I"
abc$md[which(abc$contrast=="P:AW PSY:I vs KET")] = -1*abc$md[which(abc$contrast=="P:AW PSY:I vs KET")]
abc$contrast[which(abc$contrast=="P:AW PSY:I vs KET")] = "KET vs P:AW PSY:I"
abc$md[which(abc$contrast=="P:AS PSY:I vs KET")] = -1*abc$md[which(abc$contrast=="P:AS PSY:I vs KET")]
abc$contrast[which(abc$contrast=="P:AS PSY:I vs KET")] = "KET vs P:AS PSY:I"


cb_17_colors <- c(
  "#004949", "#009292", "#FF6DB6", "#FFB6DB", 
  "#490092", "#006EDB", "#B66DFF", "#6DB6FF", 
  "#B3DBFF", "#920000", "#924900", "#DB6D00", 
  "#24FF24", "#DDAA00", "#494949", "#929292",
  "#660033"
)
names(cb_17_colors) = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10",
                        "11", "12", "13", "14b", "15", "16", "17")

abc$colors = cb_17_colors[abc$study_id]

library(scales)
library(ggplot2)
list_plots = list()
for (contrast in unique(abc$contrast)){
  plot_data <- abc[which(abc$contrast==contrast),]
  p1 = ggplot(plot_data, aes(x = time, y = md, group = study_id, color = study_id)) +
    geom_line() + 
    geom_point(aes(size = se * 10), alpha = 0.5) +
    geom_text(aes(label = study_id), vjust = -1, show.legend = FALSE) + 
    labs(
      x = "Time",
      y = "Mean difference",
      color = "Study ID",
      size = "SE"
    ) +
    theme_minimal() + ylim(-30,30) + xlim(0,170) +
    scale_color_manual(values = cb_17_colors) + ggtitle(contrast)
  list_plots[[contrast]] = p1
}
list_plots[[1]]
list_plots[[2]]
list_plots[[3]]
list_plots[[4]]
list_plots[[5]]
list_plots[[6]]
list_plots[[6]] + xlim(0,10)
list_plots[[7]]

## MBNMAtime model ----
library(MBNMAtime)
# none of 3, 4, 6, 12 is crossover. All have normal dose (none have high)
data$se = data$sd/sqrt(data$n)
nw = mb.network(data=data, reference="P:I PSY:I", cfb = rep(FALSE, length(unique(data$studyID))))
plot(nw, label.distance = 6)
timeplot(nw) # study 6 is weird for KET high and P:AW PSY:I
binplot(nw, overlay.nma = c(0, 10, 50, 100))

mbnma2 = mb.run(nw, tspline(type="ns", knots=c(6.5, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                covar="varadj", rho="dunif(0,1)", n.iter=50000)
devplot(mbnma2, n.iter=1000)
fitplot(mbnma2, n.iter=1000)
pred = predict(mbnma2, times=c(0:70), lim = "cred")
plot(pred)
plot(pred, overlay.nma=c(0, 7, 30, 70))
pred = predict(mbnma2, times=c(0:70), lim = "pred")
plot(pred)
mbnma2$model.file
mbnma2$BUGSoutput$summary # convergence seems fine
library(R2jags)
# traceplot(mbnma2$BUGSoutput)

# own model
d = mbnma2$model.arg$jagsdata
library(R2jags)
source("MBNMAtime_model_varadj_rhodunif.R")
pars.save = mbnma2$parameters.to.save
abc = jags.parallel(data = d, inits = NULL,
                    parameters.to.save = pars.save, n.chains = 3, n.iter = 50000,
                    n.burnin = 10000,DIC=T,n.thin=10,
                    model.file = model)
abc$BUGSoutput$summary
mbnma2$BUGSoutput$summary
all.equal(abc$BUGSoutput$summary[1:10,], mbnma2$BUGSoutput$summary[1:10,])
mbnma2$BUGSoutput = abc$BUGSoutput
pred = predict(mbnma2, times=c(0:70), lim = "cred")
plot(pred)
abc$BUGSoutput$summary

#saveRDS(mbnma2, "results/timeModel_painInterference_040926.RDS")

### inconstistency ----
ume <- mb.run(nw, tspline(type="ns", knots=c(6.5, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
              covar="varadj", rho="dunif(0,1)", n.iter=50000, UME=TRUE)
saveRDS(ume, "results/timeModel_ume_painInterference_040826.RDS")
mbnma2$BUGSoutput$DIC # 362
ume$BUGSoutput$DIC # 336 -> there is inconsistency
nodesplit = mb.nodesplit(nw, fun=tspline(type="ns", knots=c(6.5, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                         covar="varadj", rho="dunif(0,1)", n.iter=50000)
plot(nodesplit) # no evidence of inconsistency because of very large uncertainty
#saveRDS(nodesplit, "results/timeMode_nodesplit_painInterference_290726.RDS")

# Responders ----
library(ggplot2)
library(readxl)
df = read_xlsx("data/2. Secondary Outcomes.xlsx", na = "*")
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

colnames(df)[grepl("responders", colnames(df))]
timepoints = colnames(df)[which(grepl("responders", colnames(df)))]
timepoints = timepoints[which(!grepl("n_", timepoints))]
timepoints = timepoints[which(!grepl("_a", timepoints))]
timepoints

## timeplot ----
x_coords = vector() # timepoints
y_coords = vector() # studies
for (i in 1:length(unique(df$study_ID))){
  study_ID = unique(df$study_ID)[i]
  rel_df = df[which(df$study_ID==study_ID),timepoints]
  a = which(!is.na(rel_df[1,]))
  x_coords = c(x_coords, a)
  y_coords = c(y_coords, rep(i, length(a)))
}
dat <- data.frame(x = x_coords, y = y_coords)
ggplot(data = dat, aes(x = x, y = y)) +
  geom_point(color = "blue", size = 3) + 
  scale_x_continuous(breaks = 1:9, labels = c("1w", "2w", "3w", "4w", "5w", "6w",
                                               "7w", "8w", "9w")) + 
  # same as my definition in the other timeplots, but different from Michelle's. 1w means "in the first week"
  scale_y_continuous(breaks = 1:18, labels = c("1", "2", "3", "4", "5", "6",
                                               "7", "8", "9", "10", "11", "12",
                                               "13", "14a", "14b", "15", "16", "17")) +
  coord_cartesian(xlim = c(1, 9), ylim = c(1, 18)) +
  labs(dictionary = c(x = "Timepoints", y = "Studies")) +
  theme_light()

## descriptive analysis ----
df = df[which(df$study_ID%in%c("8", "12")),]
responders_mat = cbind(df$study_ID, df$author, df$agent, round(df$responders1/df$n_responders1,2), round(df$responders2/df$n_responders2,2),
      round(df$responders3/df$n_responders3, 2), round(df$responders4/df$n_responders4, 2), round(df$responders5/df$n_responders5, 2),
      round(df$responders6/df$n_responders6, 2), round(df$responders7/df$n_responders7, 2),
      round(df$responders8/df$n_responders8, 2))
colnames(responders_mat) = c("StudyID", "Author", "Agent", "Prop Responders 2w", "3w", "4w", "5w",
                             "6w", "7w", "8w", "9w")
View(responders_mat)

# Kim: narm=15. in the 3rd week 47% respond to P:AW PSY:I and 67% respond to KET (normal dose)
# Noppers: narm=12. 2nd week: 0% respond to PLAC, 17% respond to KET (normal dose)
#                   3rd week: 0% respond to PLAC, 25% repond to KET
#                   All other weeks: around 20 % respond for each treatment
# => similar to main analysis


# Rescue Medication ----
library(ggplot2)
library(readxl)
df = read_xlsx("data/2. Secondary Outcomes.xlsx", na = "*")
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

colnames(df)[grepl("rescue", colnames(df))]
# impute Pickering sample size from EDA
df$n_analgesic_rescue[which(df$study_ID=="13")] = c(20, 20, 20)

## descriptive analysis ----
rescue_mat = cbind(df$study_ID, df$author, df$agent, df$agent_combination, df$cumulative_dose_IV_equivalent, df$weak_analgesic_rescue,
                   df$strong_analgesic_rescue, df$n_analgesic_rescue, round(df$weak_analgesic_rescue/df$n_analgesic_rescue,2),
                   round(df$strong_analgesic_rescue/df$n_analgesic_rescue,2)) # 11, 13, 7
rescue_mat = rescue_mat[which(!is.na(rescue_mat[,6])),]
colnames(rescue_mat) = c("StudyID", "Author", "Agent", "Combination", "Dose", "Weak Analgesic", "Strong Analgesic",
                         "n", "Prop weak", "Prop strong")
# study 7 (Garrido-Suarez): narm ~18. P:AW PSY:I 6 weak 0 strong. KET (high dose: 5) + PLA 12 weak, 7 strong.
#                                                                 KET + P:AW PSY:I 0 weak, 0 strong 
# study 11 (Muller): narm = 20. PLA 14 weak NA strong, KET (dose 3) 13 weak, NA strong
# => no difference against PLA
# study 13 (Pickering): narm = 20. PLA 3 weak 2 strong, KET (dose 0.5) + PLA 2 weak 0 strong, KET + P:AW PSY:I 1 weak 1 strong
# => no difference against PLA (p > 0.5, chisq.test)

# Mobility ----
library(ggplot2)
library(readxl)
df = read_xlsx("data/2. Secondary Outcomes.xlsx", na = "*")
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

colnames(df)[grepl("mobility", colnames(df))]
timepoints = colnames(df)[which(grepl("_mobility", colnames(df)))]
timepoints = timepoints[which(grepl("m_", timepoints))]
timepoints = timepoints[which(grepl("time", timepoints))]
timepoints

## timeplot ----
x_coords = vector() # timepoints
y_coords = vector() # studies
for (i in 1:length(unique(df$study_ID))){
  study_ID = unique(df$study_ID)[i]
  rel_df = df[which(df$study_ID==study_ID),timepoints]
  a = which(!is.na(rel_df[1,]))
  x_coords = c(x_coords, a)
  y_coords = c(y_coords, rep(i, length(a)))
}
dat <- data.frame(x = x_coords, y = y_coords)
ggplot(data = dat, aes(x = x, y = y)) +
  geom_point(color = "blue", size = 3) + 
  scale_x_continuous(breaks = 1:19, labels = c("1d", "2d", "3d", "4d", "5d", "6d",
                                               "1w", "2w", "3w", "4w", "5w", "6w",
                                               "7w", "8w", "9w", "10w", "11w", "12w",
                                               ">24w")) +
  scale_y_continuous(breaks = 1:18, labels = c("1", "2", "3", "4", "5", "6",
                                               "7", "8", "9", "10", "11", "12",
                                               "13", "14a", "14b", "15", "16", "17")) +
  geom_vline(xintercept = 6.5) +
  geom_vline(xintercept = 18.5) +
  coord_cartesian(xlim = c(1, 19), ylim = c(1, 18)) +
  labs(dictionary = c(x = "Timepoints", y = "Studies")) +
  theme_light()

## descriptive analysis ----
df = df[which(df$study_ID%in%c("16")),]
mobility_mat = cbind(df$study_ID, df$author, df$agent, round(df$m_time9_mobility-df$m_baseline_mobility,2),
                   round(df$m_time12_mobility-df$m_baseline_mobility,2), round(df$m_time18_mobility-df$m_baseline_mobility,2), df$mobility_sample_size_baseline,
                   df$sd_baseline_mobility, df$mobility_scale)
colnames(mobility_mat) = c("StudyID", "Author", "Agent", "Change in mobility 3w", "6w", "12w", "n", "baseline sd", "Scale")
md_6w = df$m_time12_mobility-df$m_baseline_mobility
sd_md_6w = sqrt(df$sd_time12_mobility**2 + df$sd_baseline_mobility**2)
# no difference

# Patient satisfaction ----
library(ggplot2)
library(readxl)
df = read_xlsx("data/2. Secondary Outcomes.xlsx", na = "*")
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

colnames(df)[grepl("satisfaction", colnames(df))]
satisfaction_mat = cbind(df$study_ID, df$author, df$agent, df$agent_combination, df$cumulative_dose_IV_equivalent,
                   df$m_satisfaction_score, df$sd_satisfaction_score, df$n_satisfaction)
satisfaction_mat = satisfaction_mat[which(!is.na(satisfaction_mat[,6])),]
# only NAs




