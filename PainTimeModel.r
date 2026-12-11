library(MBNMAtime)
library(readxl)

# Primary outcome pain ----

## Prepare data ----
df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
df$m_time7_pain_standardized = df$m_time_pain7_standardized
df$SD_time7_pain_standardized = df$SD_time_pain7_standardized
### timepoints ----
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
# study 5 has one NA arm for mean pain
# throw out one arm of study 5 for which there is no standardized data on ketamine -> Michelle
df = df[-which((df$agent == "ketamine")+(df$study_ID == 5)+(is.na(df$m_time2_pain_standardized))==3),]
# Study 6 does on-treatment measurements. We only use the 1.5 dose arm whose measurements are post-treatment
# For the active comparator it's the same thing
df[which(df$study_ID==6), c("agent", "cumulative_dose_IV_equivalent", "comparator_cumulative_dose")]
ind.ket.6 = (df$study_ID==6)&(df$agent=="ketamine")&(!df$cumulative_dose_IV_equivalent==1.5)
ind.comp.6 = (df$study_ID==6)&(df$agent=="pain-active (strong) & psycho-inactive")&(!df$comparator_cumulative_dose=="15 mg/kg")
df = df[-which(ind.ket.6|ind.comp.6),]

### Combine arms ----
# crossover trial arms can be combined just as the others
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
### make dataframe for model ----
# for high conversion of ketamine study 2 has one arm ketamine high and 2 ketamine (normal)!
time = vector()
study = vector()
treatment = vector()
n = vector()
mu = vector()
sd = vector()

for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  rel_times = list_timepoints_pain[[studyID]]
  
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
              comb_mu = combine_groups_mean(df_agent[j,"sample_size_baseline"][[1]],
                                            df_agent[j,"m_baseline_pain_standardized"][[1]],
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(df_agent[j,"sample_size_baseline"][[1]],
                                          df_agent[j,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j,"SD_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = df_agent[j,"sample_size_baseline"][[1]] +
                df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]] +
                df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
            }
          }else{
            if (timepoint==0){
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          comb_sd,
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = comb_n + df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          comb_sd,
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = comb_n + df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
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
            mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
            sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
            n = c(n, df_agent[,"sample_size_baseline"][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }else{
            mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
            sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
            n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
          mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
          sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
          n = c(n, df_agent[,"sample_size_baseline"][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }else{
          mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
          sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
          n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
data$sd[which(is.na(data$sd))] = mean(data$sd, na.rm=TRUE) # impute sd for 14b

data = data[-which(data$studyID=="14a"),] # drop 14a because only baseline (due to my programing, true data does not even have baseline)
### adjust crossover studies ----
# studies 9, 11, 13, 14b, 17
# Pickering correlations 0.85
adjustfactor = function(sd1, sd0, rho){
  sqrt((sd1**2+sd0**2-2*rho*sd1*sd0)/(sd1**2+sd0**2))
}
# in the crossover studies adjust sd of any observation which is not in the baseline arm
data_ = data
rho_ = 0.85
for (studyID in c(9,11,13,"14b",17)){
  rel_data = data[which(data$studyID==studyID),]
  baseline_trt = rel_data$treatment[1]
  baseline_trt_factors = list()
  for (i in 1:length(unique(rel_data$time))){
    timepoint = unique(rel_data$time)[i]
    baseline_trt_factors = list()
    v = vector(length=length(unique(rel_data$treatment))-1)
    names(v) = unique(rel_data$treatment)[which(unique(rel_data$treatment)!=baseline_trt)]
    baseline_trt_factors[[as.character(timepoint)]] = v
    for (j in 1:length(unique(rel_data$treatment))){
      trt = unique(rel_data$treatment)[j]
      if (trt == baseline_trt){
        
        next
      }else{
        sd1_ = rel_data[which((rel_data$treatment==trt)+(rel_data$time==timepoint)==2),"sd"]
        sd0_ = rel_data[which((rel_data$treatment==baseline_trt)+(rel_data$time==timepoint)==2),"sd"]
        a = adjustfactor(sd1 = sd1_,
                         sd0 = sd0_,
                         rho_)
        data[which((data$treatment==trt)+(data$time==timepoint)+(data$studyID==studyID)==3),"sd"] = a*sd1_
        baseline_trt_factors[[as.character(timepoint)]][trt] = a*sd0_
      }
    }
    data[which((data$treatment==baseline_trt)+(data$time==timepoint)+(data$studyID==studyID)==3),
         "sd"] = mean(baseline_trt_factors[[as.character(timepoint)]])
  }
}

data$se = data$sd/sqrt(data$n) # standard errors
df$study_ID[which(df$cumulative_dose_IV_equivalent>4.9)]
df$study_ID[which(((df$cumulative_dose_IV_equivalent<4.9)+(df$cumulative_dose_IV_equivalent>0))==2)]
data$treatment[which((data$studyID%in%c(16, 15, 7, 1))+(data$treatment=="ketamine")==2)] = "ketamine high dose" # high: > 5 IV equivalents
table(data$treatment)
# rename treatments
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
data$N=data$n

## MBNMA time model ----
nw = mb.network(data=data, reference="P:I PSY:I", cfb = rep(FALSE, length(unique(data$studyID))))
plot(nw, label.distance = 6, v.scale=1)
timeplot(nw) # study 6 is weird for KET high and P:AW PSY:I
binplot(nw, overlay.nma = c(0, 10, 50, 100))
# all random params
mbnma = mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma, times=c(0:70), lim = "cred")
plot(pred)
plot(pred, overlay.nma=c(0, 7, 30, 70))
mbnma$BUGSoutput$DIC

# common
mbnma_c = mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "common", method.2 = "common", method.3 = "common"),
               covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma_c, times=c(0:70), lim = "cred")
plot(pred)
mbnma_c$BUGSoutput$DIC

# one random param
mbnma_r1 = mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "common", method.3 = "common"),
                 covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma_r1, times=c(0:70), lim = "cred")
plot(pred)
mbnma_r1$BUGSoutput$DIC

# two random params
mbnma_r2 = mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "common"),
                  covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma_r2, times=c(0:70), lim = "cred")
plot(pred)
mbnma_r2$BUGSoutput$DIC

## own time model (DIC## own time model (adjusting correctly for correlation between timepoints) ----
d = mbnma$model.arg$jagsdata
library(R2jags)
source("MBNMAtime_model_varadj_rhodunif.R")
pars.save = mbnma$parameters.to.save
mbnma2 = jags.parallel(data = d, inits = NULL,
                    parameters.to.save = pars.save, n.chains = 3, n.iter = 50000,
                    n.burnin = 10000,DIC=T,n.thin=10,
                    model.file = model)
# put bugsoutput of own model to mbnmatime model such that you can predict from it
mbnma3 = mbnma
mbnma3$BUGSoutput = mbnma2$BUGSoutput; mbnma2 = mbnma3; rm(mbnma3)
pred = predict(mbnma2, times=c(0:70), lim = "cred")
plot(pred)

#saveRDS(mbnma2, "results/timeModel_280826_highConversion.RDS")

## inconstistency ----
# ume
ume <- mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
              covar="varadj", rho="dunif(0,1)", n.iter=50000, UME=TRUE)
#saveRDS(ume, "results/timeModel_UME_270826.RDS")
# Can't compare own model to ume model because of one more parameter
mbnma$BUGSoutput$summary["deviance", c("2.5%", "50%", "97.5%")] # 269 
mbnma$BUGSoutput$summary[c("sd.beta.1", "sd.beta.2", "sd.beta.3"), c("2.5%", "50%", "97.5%")] # 3.6, 0.9, 2.8
ume$BUGSoutput$summary["deviance", c("2.5%", "50%", "97.5%")] # 317
ume$BUGSoutput$summary[c("sd.beta.1", "sd.beta.2", "sd.beta.3"), c("2.5%", "50%", "97.5%")] # 3.2, 1.0, 3.6
# Can't detect inconsistency
ume_beta1 <- mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
              covar="varadj", rho="dunif(0,1)", n.iter=50000, UME="beta.1")
ume_beta1$BUGSoutput$summary["deviance", c("2.5%", "50%", "97.5%")] # 332
ume_beta2 <- mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                    covar="varadj", rho="dunif(0,1)", n.iter=50000, UME="beta.2")
ume_beta2$BUGSoutput$summary["deviance", c("2.5%", "50%", "97.5%")] # 337
ume_beta3 <- mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                    covar="varadj", rho="dunif(0,1)", n.iter=50000, UME="beta.3")
ume_beta3$BUGSoutput$summary["deviance", c("2.5%", "50%", "97.5%")] # 334

# nodesplit
nodesplit = mb.nodesplit(nw, fun=tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                         covar="varadj", rho="dunif(0,1)", n.iter=50000)
plot(nodesplit, type="density") # no inconsistency
#saveRDS(nodesplit, "results/timeModel_nodesplit_270826.RDS")

### ket vs P:AS PSY:I
studies_keep = vector() # keep a study if it c(ketamine, P:AS PSY:I)
data1 = data
data1$treatment[which(data1$treatment=="KET high")] = "KET" 
data1 = data1[which(data1$treatment%in%c("KET", "P:AS PSY:I")),]
for (studyid in unique(data1$studyID)){
  rel_data = data1[which(data1$studyID==studyid),]
  if ("P:AS PSY:I"%in%rel_data$treatment){
    studies_keep = c(studyid, studies_keep)
  }
}
data1 = data1[which(data1$studyID%in%studies_keep),]

nw = mb.network(data=data1, reference="P:AS PSY:I", cfb = rep(FALSE, length(unique(data1$studyID))))
plot(nw, label.distance = 6, v.scale=1)
timeplot(nw) # study 6 is weird for KET high and P:AW PSY:I
binplot(nw, overlay.nma = c(0, 10, 50, 100))
# all random params
mbnma = mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
               covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma, times=c(0:70), lim = "cred")
plot(pred)
plot(pred, overlay.nma=c(0, 7, 30, 70))
mbnma$BUGSoutput$DIC

### ket vs P:AW PSY:I
studies_keep = vector() # keep a study if it c(ketamine, P:AS PSY:I)
data1 = data
data1$treatment[which(data1$treatment=="KET high")] = "KET" 
data1 = data1[which(data1$treatment%in%c("KET", "P:AW PSY:I")),]
for (studyid in unique(data1$studyID)){
  rel_data = data1[which(data1$studyID==studyid),]
  if ("P:AW PSY:I"%in%rel_data$treatment){
    studies_keep = c(studyid, studies_keep)
  }
}
data1 = data1[which(data1$studyID%in%studies_keep),]

nw = mb.network(data=data1, reference="P:AW PSY:I", cfb = rep(FALSE, length(unique(data1$studyID))))
plot(nw, label.distance = 6, v.scale=1)
timeplot(nw) # study 6 is weird for KET high and P:AW PSY:I
binplot(nw, overlay.nma = c(0, 10, 50, 100))
# all random params
mbnma = mb.run(nw, tspline(type="ns", knots=c(7, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
               covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma, times=c(0:70), lim = "cred")
plot(pred)
plot(pred, overlay.nma=c(0, 7, 30, 70))
mbnma$BUGSoutput$DIC



### raw time plot ----
# need dataframe with: time, mean difference, contrast, study, standard error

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
    theme_minimal() + ylim(-3.5,2) + xlim(0,170) +
    scale_color_manual(values = cb_17_colors) + ggtitle(contrast)
  list_plots[[contrast]] = p1
}
list_plots[[1]]
list_plots[[2]]
list_plots[[2]] + xlim(0,20) # study 13, Ket less effective than P:I, PSY:I
list_plots[[3]]
list_plots[[4]]
list_plots[[5]]
list_plots[[6]] # study8 and study 3 Ket less effective than P:AW PSY:I
list_plots[[7]]
list_plots[[7]] + xlim(0,30)
list_plots[[8]]
list_plots[[9]]
#saveRDS(list_plots, "results/time_rawData_Plots.rds")

data_ref = data[which(data$treatment=="P:I PSY:I"),]
ynew = vector() # normalized
for (studyID in unique(data_ref$studyID)){
  rel_df = data_ref[which(data_ref$studyID==studyID),]
  ynew = c(ynew, rel_df$y-rel_df$y[1])
}
ggplot(data_ref, aes(x = time, y = y, group = studyID, color = studyID)) +
  geom_line() + 
  geom_point(aes(size = se * 10), alpha = 0.5) +
  geom_text(aes(label = studyID), vjust = -1, show.legend = FALSE) + 
  labs(
    x = "Time",
    y = "Pain relief",
    color = "Study ID",
    size = "SE"
  ) +
  theme_minimal() + xlim(0,170) +
  scale_color_manual(values = cb_17_colors)

data_ref2 = data_ref; data_ref2$y = ynew
p=ggplot(data_ref2, aes(x = time, y = y, group = studyID, color = studyID)) +
  geom_line() + 
  geom_point(aes(size = se * 10), alpha = 0.5) +
  geom_text(aes(label = studyID), vjust = -1, show.legend = FALSE) + 
  labs(
    x = "Time",
    y = "Pain relief",
    color = "Study ID",
    size = "SE"
  ) +
  theme_minimal() + xlim(0,100) +
  scale_color_manual(values = cb_17_colors)

ggplot(data_ref2, aes(x = time, y = y, group = studyID, color = studyID)) +
  geom_line() + 
  geom_point(aes(size = se * 10), alpha = 0.5) +
  geom_text(aes(label = studyID), vjust = -1, show.legend = FALSE) + 
  labs(
    x = "Time",
    y = "Pain relief",
    color = "Study ID",
    size = "SE"
  ) +
  theme_minimal() + xlim(0,30) +
  scale_color_manual(values = cb_17_colors) # in study one P:I PSY:I is very strong (this is supposed to be placebo)

#saveRDS(p, "results/time_rawData_PIPSYIplot.rds")

# Sensitivity other knots ----
# 0.33, 0.67
knots = quantile(nw$data.ab$time[which(nw$data.ab$time>0)], c(0.33, 0.67))  # 17, 41
mbnma = mb.run(nw, tspline(type="ns", knots=knots, method.1 = "random", method.2 = "random", method.3 = "random"),
               covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma, times=c(0:70), lim = "cred")
plot(pred)
# own model
d = mbnma$model.arg$jagsdata
library(R2jags)
source("MBNMAtime_model_varadj_rhodunif.R")
pars.save = mbnma$parameters.to.save
mbnma2 = jags.parallel(data = d, inits = NULL,
                       parameters.to.save = pars.save, n.chains = 3, n.iter = 50000,
                       n.burnin = 10000,DIC=T,n.thin=10,
                       model.file = model)
# put bugsoutput of own model to mbnmatime model such that you can predict from it
mbnma3 = mbnma
mbnma3$BUGSoutput = mbnma2$BUGSoutput; mbnma2 = mbnma3; rm(mbnma3)
pred = predict(mbnma2, times=c(0:70), lim = "cred")
plot(pred)
#saveRDS(mbnma2, "results/timeModel_020926_knots033067.RDS")

# 0.2, 0.8
knots = quantile(nw$data.ab$time[which(nw$data.ab$time>0)], c(0.2, 0.8)) # 10, 59
mbnma = mb.run(nw, tspline(type="ns", knots=knots, method.1 = "random", method.2 = "random", method.3 = "random"),
               covar="varadj", rho="dunif(0,1)", n.iter=50000)
pred = predict(mbnma, times=c(0:70), lim = "cred")
plot(pred)
# own model
d = mbnma$model.arg$jagsdata
library(R2jags)
source("MBNMAtime_model_varadj_rhodunif.R")
pars.save = mbnma$parameters.to.save
mbnma2 = jags.parallel(data = d, inits = NULL,
                       parameters.to.save = pars.save, n.chains = 3, n.iter = 50000,
                       n.burnin = 10000,DIC=T,n.thin=10,
                       model.file = model)
# put bugsoutput of own model to mbnmatime model such that you can predict from it
mbnma3 = mbnma
mbnma3$BUGSoutput = mbnma2$BUGSoutput; mbnma2 = mbnma3; rm(mbnma3)
pred = predict(mbnma2, times=c(0:70), lim = "cred")
plot(pred)
#saveRDS(mbnma2, "results/timeModel_020926_knots0208.RDS")

# Sensitivity ROB ----
library(MBNMAtime)

## Preparing data ----
df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
df$m_time7_pain_standardized = df$m_time_pain7_standardized
df$SD_time7_pain_standardized = df$SD_time_pain7_standardized

# high ROB: 2, 5, 9, 11, 14b, 15, 17
df = df[which(!df$study_ID%in%c("2", "5", "9", "11", "14b", "15", "17")),]
### timepoints ----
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

# Study 6 does on-treatment measurements. We only use the 1.5 dose arm whose measurements are post-treatment
# For the active comparator it's the same thing
df[which(df$study_ID==6), c("agent", "cumulative_dose_IV_equivalent", "comparator_cumulative_dose")]
ind.ket.6 = (df$study_ID==6)&(df$agent=="ketamine")&(!df$cumulative_dose_IV_equivalent==1.5)
ind.comp.6 = (df$study_ID==6)&(df$agent=="pain-active (strong) & psycho-inactive")&(!df$comparator_cumulative_dose=="15 mg/kg")
df = df[-which(ind.ket.6|ind.comp.6),]

### Combine arms ----
# crossover trial arms can be combined just as the others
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
### make dataframe ----
# for high conversion of ketamine study 2 has one arm ketamine high and 2 ketamine (normal)!
time = vector()
study = vector()
treatment = vector()
n = vector()
mu = vector()
sd = vector()

for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  rel_times = list_timepoints_pain[[studyID]]
  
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
              comb_mu = combine_groups_mean(df_agent[j,"sample_size_baseline"][[1]],
                                            df_agent[j,"m_baseline_pain_standardized"][[1]],
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(df_agent[j,"sample_size_baseline"][[1]],
                                          df_agent[j,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j,"SD_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = df_agent[j,"sample_size_baseline"][[1]] +
                df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]] +
                df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
            }
          }else{
            if (timepoint==0){
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          comb_sd,
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = comb_n + df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          comb_sd,
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = comb_n + df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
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
            mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
            sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
            n = c(n, df_agent[,"sample_size_baseline"][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }else{
            mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
            sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
            n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
          mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
          sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
          n = c(n, df_agent[,"sample_size_baseline"][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }else{
          mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
          sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
          n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
data$sd[which(is.na(data$sd))] = mean(data$sd, na.rm=TRUE) # impute sd for 14b

data = data[-which(data$studyID=="14a"),] # drop 14a because only baseline (due to my programing, true data does not even have baseline)
### adjust crossover studies ----
# studies 13
# Pickering correlations 0.85
adjustfactor = function(sd1, sd0, rho){
  sqrt((sd1**2+sd0**2-2*rho*sd1*sd0)/(sd1**2+sd0**2))
}
# in the crossover studies adjust sd of any observation which is not in the baseline arm
data_ = data
rho_ = 0.85
for (studyID in c(13)){
  rel_data = data[which(data$studyID==studyID),]
  baseline_trt = rel_data$treatment[1]
  baseline_trt_factors = list()
  for (i in 1:length(unique(rel_data$time))){
    timepoint = unique(rel_data$time)[i]
    baseline_trt_factors = list()
    print(i)
    print(length(unique(rel_data$treatment))-1)
    v = vector(length=length(unique(rel_data$treatment))-1)
    names(v) = unique(rel_data$treatment)[which(unique(rel_data$treatment)!=baseline_trt)]
    baseline_trt_factors[[as.character(timepoint)]] = v
    for (j in 1:length(unique(rel_data$treatment))){
      trt = unique(rel_data$treatment)[j]
      if (trt == baseline_trt){
        
        next
      }else{
        sd1_ = rel_data[which((rel_data$treatment==trt)+(rel_data$time==timepoint)==2),"sd"]
        sd0_ = rel_data[which((rel_data$treatment==baseline_trt)+(rel_data$time==timepoint)==2),"sd"]
        a = adjustfactor(sd1 = sd1_,
                         sd0 = sd0_,
                         rho_)
        data[which((data$treatment==trt)+(data$time==timepoint)+(data$studyID==studyID)==3),"sd"] = a*sd1_
        baseline_trt_factors[[as.character(timepoint)]][trt] = a*sd0_
      }
    }
    data[which((data$treatment==baseline_trt)+(data$time==timepoint)+(data$studyID==studyID)==3),
         "sd"] = mean(baseline_trt_factors[[as.character(timepoint)]])
  }
}

data$se = data$sd/sqrt(data$n) # standard errors
df$study_ID[which(df$cumulative_dose_IV_equivalent>4.9)]
df$study_ID[which(((df$cumulative_dose_IV_equivalent<4.9)+(df$cumulative_dose_IV_equivalent>0))==2)]
data$treatment[which((data$studyID%in%c(16, 15, 7, 1))+(data$treatment=="ketamine")==2)] = "ketamine high dose" # high: > 5 IV equivalents
table(data$treatment)

# rename treatments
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

## MBNMA time model ----
nw = mb.network(data=data, reference="P:I PSY:I", cfb = rep(FALSE, length(unique(data$studyID))))
plot(nw, label.distance = 6)
mbnma2 = mb.run(nw, tspline(type="ns", knots=c(6.5, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                covar="varadj", rho="dunif(0,1)", n.iter=50000)

## own time model ----
### how to use your own model in MBNMAtime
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
abc$BUGSoutput$summary # good convergence

#saveRDS(mbnma2, "results/timeModel_notHighROB_280826.RDS")

# Sensitivity pain syndrome ----
df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
cbind(df$study_ID, df$pain_syndrome_type)
df$m_time7_pain_standardized = df$m_time_pain7_standardized
df$SD_time7_pain_standardized = df$SD_time_pain7_standardized
for(i in 1:nrow(df)){
  if (i == 1){
    ptype = df$pain_syndrome_type[i]
  }else{
    if (!is.na(df$pain_syndrome_type[i])){
      ptype = df$pain_syndrome_type[i]
    }
  }
  df$pain_syndrome_type[i] = ptype
}
cbind(df$study_ID, df$pain_syndrome_type)
unique(df$study_ID[which(df$pain_syndrome_type=="Nociplastic")]) # 3, 6, 11, 12, 15, 16, 17
unique(df$study_ID[which(df$pain_syndrome_type=="Neuropathic")]) # 1, 2, 5, 7, 8, 10, 13, 14a, 14b
unique(df$study_ID[which(df$pain_syndrome_type=="Nociceptive")]) # 9
unique(df$study_ID[which(df$pain_syndrome_type=="Not defined")]) # 4

## Nociplastic ----
df = df[which(df$study_ID%in%c("3", "6", "11", "12", "15", "16", "17")),]
### timepoints ----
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
# Study 6 does on-treatment measurements. We only use the 1.5 dose arm whose measurements are post-treatment
# For the active comparator it's the same thing
df[which(df$study_ID==6), c("agent", "cumulative_dose_IV_equivalent", "comparator_cumulative_dose")]
ind.ket.6 = (df$study_ID==6)&(df$agent=="ketamine")&(!df$cumulative_dose_IV_equivalent==1.5)
ind.comp.6 = (df$study_ID==6)&(df$agent=="pain-active (strong) & psycho-inactive")&(!df$comparator_cumulative_dose=="15 mg/kg")
df = df[-which(ind.ket.6|ind.comp.6),]
### Combine arms ----
# crossover trial arms can be combined just as the others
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
### make dataframe ----
# for high conversion of ketamine study 2 has one arm ketamine high and 2 ketamine (normal)!
time = vector()
study = vector()
treatment = vector()
n = vector()
mu = vector()
sd = vector()

for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  rel_times = list_timepoints_pain[[studyID]]
  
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
              comb_mu = combine_groups_mean(df_agent[j,"sample_size_baseline"][[1]],
                                            df_agent[j,"m_baseline_pain_standardized"][[1]],
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(df_agent[j,"sample_size_baseline"][[1]],
                                          df_agent[j,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j,"SD_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = df_agent[j,"sample_size_baseline"][[1]] +
                df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]] +
                df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
            }
          }else{
            if (timepoint==0){
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          comb_sd,
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = comb_n + df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          comb_sd,
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = comb_n + df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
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
            mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
            sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
            n = c(n, df_agent[,"sample_size_baseline"][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }else{
            mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
            sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
            n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
          mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
          sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
          n = c(n, df_agent[,"sample_size_baseline"][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }else{
          mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
          sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
          n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
data$sd[which(is.na(data$sd))] = mean(data$sd, na.rm=TRUE) # impute sd for 14b

### adjust crossover studies ----
unique(data$studyID)
# studies 9, 11, 13, 14a, 14b, 17 -> 11, 17
# Pickering correlations 0.85
adjustfactor = function(sd1, sd0, rho){
  sqrt((sd1**2+sd0**2-2*rho*sd1*sd0)/(sd1**2+sd0**2))
}
# in the crossover studies adjust sd of any observation which is not in the baseline arm
data_ = data
rho_ = 0.85
for (studyID in c(11, 17)){
  rel_data = data[which(data$studyID==studyID),]
  baseline_trt = rel_data$treatment[1]
  baseline_trt_factors = list()
  for (i in 1:length(unique(rel_data$time))){
    timepoint = unique(rel_data$time)[i]
    baseline_trt_factors = list()
    print(i)
    print(length(unique(rel_data$treatment))-1)
    v = vector(length=length(unique(rel_data$treatment))-1)
    names(v) = unique(rel_data$treatment)[which(unique(rel_data$treatment)!=baseline_trt)]
    baseline_trt_factors[[as.character(timepoint)]] = v
    for (j in 1:length(unique(rel_data$treatment))){
      trt = unique(rel_data$treatment)[j]
      if (trt == baseline_trt){
        
        next
      }else{
        sd1_ = rel_data[which((rel_data$treatment==trt)+(rel_data$time==timepoint)==2),"sd"]
        sd0_ = rel_data[which((rel_data$treatment==baseline_trt)+(rel_data$time==timepoint)==2),"sd"]
        a = adjustfactor(sd1 = sd1_,
                         sd0 = sd0_,
                         rho_)
        data[which((data$treatment==trt)+(data$time==timepoint)+(data$studyID==studyID)==3),"sd"] = a*sd1_
        baseline_trt_factors[[as.character(timepoint)]][trt] = a*sd0_
      }
    }
    data[which((data$treatment==baseline_trt)+(data$time==timepoint)+(data$studyID==studyID)==3),
         "sd"] = mean(baseline_trt_factors[[as.character(timepoint)]])
  }
}

data$se = data$sd/sqrt(data$n) # standard errors
df$study_ID[which(df$cumulative_dose_IV_equivalent>4.9)]
df$study_ID[which(((df$cumulative_dose_IV_equivalent<4.9)+(df$cumulative_dose_IV_equivalent>0))==2)]
data$treatment[which((data$studyID%in%c(16, 15, 7, 1))+(data$treatment=="ketamine")==2)] = "ketamine high dose" # high: > 5 IV equivalents
table(data$treatment)
# rename treatments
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



### MBNMA time model ----
nw = mb.network(data=data, reference="P:I PSY:I", cfb = rep(FALSE, length(unique(data$studyID))))
plot(nw, label.distance = 6)
mbnma2 = mb.run(nw, tspline(type="ns", knots=c(6.5, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                covar="varadj", rho="dunif(0,1)", n.iter=50000)

## own time model ----
### how to use your own model in MBNMAtime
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

#saveRDS(mbnma2, "results/timeModel_nociplastic_280826.RDS")

## Neuropathic ----
df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
cbind(df$study_ID, df$pain_syndrome_type)
df$m_time7_pain_standardized = df$m_time_pain7_standardized
df$SD_time7_pain_standardized = df$SD_time_pain7_standardized
for(i in 1:nrow(df)){
  if (i == 1){
    ptype = df$pain_syndrome_type[i]
  }else{
    if (!is.na(df$pain_syndrome_type[i])){
      ptype = df$pain_syndrome_type[i]
    }
  }
  df$pain_syndrome_type[i] = ptype
}


df = df[which(df$study_ID%in%c("1", "2", "5", "7", "8", "10", "13", "14b")),]
### timepoints ----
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

df = df[-which((df$agent == "ketamine")+(df$study_ID == 5)+(is.na(df$m_time2_pain_standardized))==3),]
### Combine arms ----
# crossover trial arms can be combined just as the others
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
### make dataframe ----
# for high conversion of ketamine study 2 has one arm ketamine high and 2 ketamine (normal)!
time = vector()
study = vector()
treatment = vector()
n = vector()
mu = vector()
sd = vector()

for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  rel_times = list_timepoints_pain[[studyID]]
  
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
              comb_mu = combine_groups_mean(df_agent[j,"sample_size_baseline"][[1]],
                                            df_agent[j,"m_baseline_pain_standardized"][[1]],
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(df_agent[j,"sample_size_baseline"][[1]],
                                          df_agent[j,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j,"SD_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = df_agent[j,"sample_size_baseline"][[1]] +
                df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]] +
                df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
            }
          }else{
            if (timepoint==0){
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          comb_sd,
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = comb_n + df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          comb_sd,
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = comb_n + df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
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
            mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
            sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
            n = c(n, df_agent[,"sample_size_baseline"][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }else{
            mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
            sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
            n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
          mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
          sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
          n = c(n, df_agent[,"sample_size_baseline"][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }else{
          mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
          sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
          n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
data$sd[which(is.na(data$sd))] = mean(data$sd, na.rm=TRUE) # impute sd for 14b

### adjust crossover studies ----
unique(data$studyID)
# studies 9, 11, 13, 14a, 14b, 17 -> 13
# Pickering correlations 0.85
adjustfactor = function(sd1, sd0, rho){
  sqrt((sd1**2+sd0**2-2*rho*sd1*sd0)/(sd1**2+sd0**2))
}
# in the crossover studies adjust sd of any observation which is not in the baseline arm
data_ = data
rho_ = 0.85
for (studyID in c(13)){
  rel_data = data[which(data$studyID==studyID),]
  baseline_trt = rel_data$treatment[1]
  baseline_trt_factors = list()
  for (i in 1:length(unique(rel_data$time))){
    timepoint = unique(rel_data$time)[i]
    baseline_trt_factors = list()
    print(i)
    print(length(unique(rel_data$treatment))-1)
    v = vector(length=length(unique(rel_data$treatment))-1)
    names(v) = unique(rel_data$treatment)[which(unique(rel_data$treatment)!=baseline_trt)]
    baseline_trt_factors[[as.character(timepoint)]] = v
    for (j in 1:length(unique(rel_data$treatment))){
      trt = unique(rel_data$treatment)[j]
      if (trt == baseline_trt){
        
        next
      }else{
        sd1_ = rel_data[which((rel_data$treatment==trt)+(rel_data$time==timepoint)==2),"sd"]
        sd0_ = rel_data[which((rel_data$treatment==baseline_trt)+(rel_data$time==timepoint)==2),"sd"]
        a = adjustfactor(sd1 = sd1_,
                         sd0 = sd0_,
                         rho_)
        data[which((data$treatment==trt)+(data$time==timepoint)+(data$studyID==studyID)==3),"sd"] = a*sd1_
        baseline_trt_factors[[as.character(timepoint)]][trt] = a*sd0_
      }
    }
    data[which((data$treatment==baseline_trt)+(data$time==timepoint)+(data$studyID==studyID)==3),
         "sd"] = mean(baseline_trt_factors[[as.character(timepoint)]])
  }
}

data$se = data$sd/sqrt(data$n) # standard errors
df$study_ID[which(df$cumulative_dose_IV_equivalent>4.9)]
df$study_ID[which(((df$cumulative_dose_IV_equivalent<4.9)+(df$cumulative_dose_IV_equivalent>0))==2)]
data$treatment[which((data$studyID%in%c(16, 15, 7, 1))+(data$treatment=="ketamine")==2)] = "ketamine high dose" # high: > 5 IV equivalents
table(data$treatment)
# rename treatments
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



### MBNMA time model ----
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


## own time model ----
### how to use your own model in MBNMAtime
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
pred = predict(mbnma2, times=c(0:30), lim = "cred")
plot(pred)
abc$BUGSoutput$summary

#saveRDS(mbnma2, "results/timeModel_neuropathic_040826.RDS")

# Sensitivity Plot Digitizer ----
df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
df$m_time7_pain_standardized = df$m_time_pain7_standardized
df$SD_time7_pain_standardized = df$SD_time_pain7_standardized
df = df[which(!df$study_ID%in%c("2", "4", "5", "7", "10", "11", "12", "13",
                                "14b", "16")),]

### timepoints ----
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

# Study 6 does on-treatment measurements. We only use the 1.5 dose arm whose measurements are post-treatment
# For the active comparator it's the same thing
df[which(df$study_ID==6), c("agent", "cumulative_dose_IV_equivalent", "comparator_cumulative_dose")]
ind.ket.6 = (df$study_ID==6)&(df$agent=="ketamine")&(!df$cumulative_dose_IV_equivalent==1.5)
ind.comp.6 = (df$study_ID==6)&(df$agent=="pain-active (strong) & psycho-inactive")&(!df$comparator_cumulative_dose=="15 mg/kg")
df = df[-which(ind.ket.6|ind.comp.6),]
### Combine arms ----
# crossover trial arms can be combined just as the others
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
### make dataframe ----
# for high conversion of ketamine study 2 has one arm ketamine high and 2 ketamine (normal)!
time = vector()
study = vector()
treatment = vector()
n = vector()
mu = vector()
sd = vector()

for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  rel_times = list_timepoints_pain[[studyID]]
  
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
              comb_mu = combine_groups_mean(df_agent[j,"sample_size_baseline"][[1]],
                                            df_agent[j,"m_baseline_pain_standardized"][[1]],
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(df_agent[j,"sample_size_baseline"][[1]],
                                          df_agent[j,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j,"SD_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = df_agent[j,"sample_size_baseline"][[1]] +
                df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]] +
                df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
            }
          }else{
            if (timepoint==0){
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          comb_sd,
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = comb_n + df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          comb_sd,
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = comb_n + df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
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
            mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
            sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
            n = c(n, df_agent[,"sample_size_baseline"][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }else{
            mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
            sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
            n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
          mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
          sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
          n = c(n, df_agent[,"sample_size_baseline"][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }else{
          mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
          sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
          n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
data$sd[which(is.na(data$sd))] = mean(data$sd, na.rm=TRUE) # impute sd for 14b
data = data[-which(data$studyID=="14a"),] 
### adjust crossover studies ----
unique(data$studyID)
# studies 9, 11, 13, 14a, 14b, 17 -> 9, 17
# Pickering correlations 0.85
adjustfactor = function(sd1, sd0, rho){
  sqrt((sd1**2+sd0**2-2*rho*sd1*sd0)/(sd1**2+sd0**2))
}
# in the crossover studies adjust sd of any observation which is not in the baseline arm
data_ = data
rho_ = 0.85
for (studyID in c(9, 17)){
  rel_data = data[which(data$studyID==studyID),]
  baseline_trt = rel_data$treatment[1]
  baseline_trt_factors = list()
  for (i in 1:length(unique(rel_data$time))){
    timepoint = unique(rel_data$time)[i]
    baseline_trt_factors = list()
    print(i)
    print(length(unique(rel_data$treatment))-1)
    v = vector(length=length(unique(rel_data$treatment))-1)
    names(v) = unique(rel_data$treatment)[which(unique(rel_data$treatment)!=baseline_trt)]
    baseline_trt_factors[[as.character(timepoint)]] = v
    for (j in 1:length(unique(rel_data$treatment))){
      trt = unique(rel_data$treatment)[j]
      if (trt == baseline_trt){
        
        next
      }else{
        sd1_ = rel_data[which((rel_data$treatment==trt)+(rel_data$time==timepoint)==2),"sd"]
        sd0_ = rel_data[which((rel_data$treatment==baseline_trt)+(rel_data$time==timepoint)==2),"sd"]
        a = adjustfactor(sd1 = sd1_,
                         sd0 = sd0_,
                         rho_)
        data[which((data$treatment==trt)+(data$time==timepoint)+(data$studyID==studyID)==3),"sd"] = a*sd1_
        baseline_trt_factors[[as.character(timepoint)]][trt] = a*sd0_
      }
    }
    data[which((data$treatment==baseline_trt)+(data$time==timepoint)+(data$studyID==studyID)==3),
         "sd"] = mean(baseline_trt_factors[[as.character(timepoint)]])
  }
}

data$se = data$sd/sqrt(data$n) # standard errors
df$study_ID[which(df$cumulative_dose_IV_equivalent>4.9)]
df$study_ID[which(((df$cumulative_dose_IV_equivalent<4.9)+(df$cumulative_dose_IV_equivalent>0))==2)]
data$treatment[which((data$studyID%in%c(16, 15, 7, 1))+(data$treatment=="ketamine")==2)] = "ketamine high dose" # high: > 5 IV equivalents
table(data$treatment)
# rename treatments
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



### MBNMA time model ----
nw = mb.network(data=data, reference="P:I PSY:I", cfb = rep(FALSE, length(unique(data$studyID))))
plot(nw, label.distance = 6)
mbnma2 = mb.run(nw, tspline(type="ns", knots=c(6.5, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                covar="varadj", rho="dunif(0,1)", n.iter=50000)


## own time model ----
### how to use your own model in MBNMAtime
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
pred = predict(mbnma2, times=c(0:30), lim = "cred")
plot(pred)
abc$BUGSoutput$summary

#saveRDS(mbnma2, "results/timeModel_noPlotDigitizer_280826.RDS")

# Sensitivity star shaped ----
library(MBNMAtime)
library(readxl)

df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
df$m_time7_pain_standardized = df$m_time_pain7_standardized
df$SD_time7_pain_standardized = df$SD_time_pain7_standardized
## timepoints ----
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
# Study 6 does on-treatment measurements. We only use the 1.5 dose arm whose measurements are post-treatment
# For the active comparator it's the same thing
df[which(df$study_ID==6), c("agent", "cumulative_dose_IV_equivalent", "comparator_cumulative_dose")]
ind.ket.6 = (df$study_ID==6)&(df$agent=="ketamine")&(!df$cumulative_dose_IV_equivalent==1.5)
ind.comp.6 = (df$study_ID==6)&(df$agent=="pain-active (strong) & psycho-inactive")&(!df$comparator_cumulative_dose=="15 mg/kg")
df = df[-which(ind.ket.6|ind.comp.6),]

## Combine arms ----
# crossover trial arms can be combined just as the others
combine_groups_mean = function(n1, m1, n2, m2){
  return((n1*m1+n2*m2)/(n1+n2))
}
combine_groups_sd = function(n1,  m1, n2, m2, sd1, sd2){
  return(sqrt(((n1-1)*sd1**2+(n2-1)*sd2**2+(n1*n2)/(n1+n2)*(m1**2+m2**2-2*m1*m2))/(n1+n2-1)))
}
# duplicate treatments
# throw out one arm of study 5 for which there is no standardized data on ketamine -> Michelle

df = df[-which((df$agent == "ketamine")+(df$study_ID == 5)+(is.na(df$m_time2_pain_standardized))==3),]
l_dup = list()
for (studyID in unique(df$study_ID)){
  abc = df$agent[which(df$study_ID==studyID)]
  if (sum(duplicated(abc))>0){
    l_dup[[studyID]] = unique(abc[which(duplicated(abc))])
  }else{
    next
  }
}
## make dataframe ----
# for high conversion of ketamine study 2 has one arm ketamine high and 2 ketamine (normal)!
time = vector()
study = vector()
treatment = vector()
n = vector()
mu = vector()
sd = vector()

for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  rel_times = list_timepoints_pain[[studyID]]
  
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
              comb_mu = combine_groups_mean(df_agent[j,"sample_size_baseline"][[1]],
                                            df_agent[j,"m_baseline_pain_standardized"][[1]],
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(df_agent[j,"sample_size_baseline"][[1]],
                                          df_agent[j,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          df_agent[j,"SD_baseline_pain_standardized"][[1]],
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = df_agent[j,"sample_size_baseline"][[1]] +
                df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = df_agent[j,paste("sample_size_time",timepoint, sep="")][[1]] +
                df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
            }
          }else{
            if (timepoint==0){
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,"sample_size_baseline"][[1]],
                                            df_agent[j+1,"m_baseline_pain_standardized"][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,"sample_size_baseline"][[1]],
                                          df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                          comb_sd,
                                          df_agent[j+1,"SD_baseline_pain_standardized"][[1]])
              comb_n = comb_n + df_agent[j+1,"sample_size_baseline"][[1]]
            }else{
              comb_mu = combine_groups_mean(comb_n, comb_mu,
                                            df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                            df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_sd = combine_groups_sd(comb_n, comb_mu,
                                          df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]],
                                          df_agent[j+1,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]],
                                          comb_sd,
                                          df_agent[j+1,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
              comb_n = comb_n + df_agent[j+1,paste("sample_size_time",timepoint, sep="")][[1]]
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
            mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
            sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
            n = c(n, df_agent[,"sample_size_baseline"][[1]])
            study = c(study, studyID)
            treatment = c(treatment, agent)
            time = c(time, timepoint)
          }else{
            mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
            sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
            n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
          mu = c(mu, df_agent[,"m_baseline_pain_standardized"][[1]])
          sd = c(sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
          n = c(n, df_agent[,"sample_size_baseline"][[1]])
          study = c(study, studyID)
          treatment = c(treatment, agent)
          time = c(time, timepoint)
        }else{
          mu = c(mu, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
          sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
          n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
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
data$sd[which(is.na(data$sd))] = mean(data$sd, na.rm=TRUE) # impute sd for 14b

data = data[-which(data$studyID=="14a"),] # drop 14a because only baseline (due to my programing, true data does not even have baseline)
## adjust crossover studies ----
# studies 9, 11, 13, 14b, 17
# Pickering correlations 0.85
adjustfactor = function(sd1, sd0, rho){
  sqrt((sd1**2+sd0**2-2*rho*sd1*sd0)/(sd1**2+sd0**2))
}
# in the crossover studies adjust sd of any observation which is not in the baseline arm
data_ = data
rho_ = 0.85
for (studyID in c(9,11,13,"14b",17)){
  rel_data = data[which(data$studyID==studyID),]
  baseline_trt = rel_data$treatment[1]
  baseline_trt_factors = list()
  for (i in 1:length(unique(rel_data$time))){
    timepoint = unique(rel_data$time)[i]
    baseline_trt_factors = list()
    v = vector(length=length(unique(rel_data$treatment))-1)
    names(v) = unique(rel_data$treatment)[which(unique(rel_data$treatment)!=baseline_trt)]
    baseline_trt_factors[[as.character(timepoint)]] = v
    for (j in 1:length(unique(rel_data$treatment))){
      trt = unique(rel_data$treatment)[j]
      if (trt == baseline_trt){
        
        next
      }else{
        sd1_ = rel_data[which((rel_data$treatment==trt)+(rel_data$time==timepoint)==2),"sd"]
        sd0_ = rel_data[which((rel_data$treatment==baseline_trt)+(rel_data$time==timepoint)==2),"sd"]
        a = adjustfactor(sd1 = sd1_,
                         sd0 = sd0_,
                         rho_)
        data[which((data$treatment==trt)+(data$time==timepoint)+(data$studyID==studyID)==3),"sd"] = a*sd1_
        baseline_trt_factors[[as.character(timepoint)]][trt] = a*sd0_
      }
    }
    data[which((data$treatment==baseline_trt)+(data$time==timepoint)+(data$studyID==studyID)==3),
         "sd"] = mean(baseline_trt_factors[[as.character(timepoint)]])
  }
}

data$se = data$sd/sqrt(data$n) # standard errors
df$study_ID[which(df$cumulative_dose_IV_equivalent>4.9)]
df$study_ID[which(((df$cumulative_dose_IV_equivalent<4.9)+(df$cumulative_dose_IV_equivalent>0))==2)]
data$treatment[which((data$studyID%in%c(16, 15, 7, 1))+(data$treatment=="ketamine")==2)] = "ketamine high dose" # high: > 5 IV equivalents
table(data$treatment)
# rename treatments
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
data$N=data$n

data = data[which(!data$treatment%in%c("P:AS PSY:I", "P:AW PSY:I", "P:I PSY:A")),]
data = data[which(!data$studyID%in%c("4", "7", "15", "12", "8")),] # 182 patients thrown out in studies and some in arms

nw = mb.network(data=data, reference="P:I PSY:I", cfb = rep(FALSE, length(unique(data$studyID))))
plot(nw, label.distance = 6, v.scale=1)
mbnma2 = mb.run(nw, tspline(type="ns", knots=c(6.5, 30), method.1 = "random", method.2 = "random", method.3 = "random"),
                covar="varadj", rho="dunif(0,1)", n.iter=50000)
## own time model ----
### how to use your own model in MBNMAtime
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

#saveRDS(mbnma2, "results/timeModel_starShaped_280826.RDS")






