library(readxl)
library(dosresmeta)
library(ggplot2)
library(ggrepel)
library(tidyverse)

# Dose model ----
# pain-inactive & psycho-inactive and pain inactive & psych inactive is ket dose 0

# making the data
df = read.csv("data/data_derivations/Primary_middleDoseConversion.csv")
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
}# throw out one arm of study 5 for which there is no standardized data on ketamine
df = df[-which((df$agent == "ketamine")+(df$study_ID == 5)+(is.na(df$m_time2_pain_standardized))==3),]

# only keep arms with ketamine, pain-inactive & psycho-inactive and pain-inactive & psycho-active
df = df[which(df$agent%in%c("ketamine", "pain-inactive & psycho-inactive", "pain-inactive & psycho-active")),]

list_agents = list()
for (studyID in unique(df$study_ID)){
  list_agents[[studyID]] = df$agent[which(df$study_ID==studyID)]
}
# study 7 has only ketamine at same dose
# 4 has only ketamine at same dose
# in 6 patients receive every week 0.5. after each week outcome is measured. coded: after week 2 cumulative dose = 1, week 3 1.5
# 8 only one arm
# 13 both ketamine arms have the same ketamine dose -> combine arms

df = df[which(!(df$study_ID%in%c("4", "8", "7"))),]

# at or around 3 weeks

# find all studies that provide data for week 3
week = 3
v = vector()
d = vector()
t = vector()
for(i in 1:nrow(df)){
  if(!is.na(df$m_time8_pain_standardized[i])){
    v = c(v, df$m_time8_pain_standardized[i])
    d = c(d, 21)
    t = c(t, 8)
  }else{
    if(!is.na(df$m_time7_pain_standardized[i])){
      v = c(v, df$m_time7_pain_standardized[i])
      d = c(d, 13)
      t = c(t, 7)
    }else{
      if(!is.na(df$m_time6_pain_standardized[i])){
        v = c(v, df$m_time6_pain_standardized[i])
        d = c(d, 6)
        t = c(t, 6)
      }else{
        if(!is.na(df$m_time5_pain_standardized[i])){
          v = c(v, df$m_time5_pain_standardized[i])
          d = c(d, 5)
          t = c(t, 5)
        }else{
          if(!is.na(df$m_time4_pain_standardized[i])){
            v = c(v, df$m_time4_pain_standardized[i])
            d = c(d, 4)
            t = c(t, 4)
          }else{
            if(!is.na(df$m_time3_pain_standardized[i])){
              v = c(v, df$m_time3_pain_standardized[i])
              d = c(d, 3)
              t = c(t, 3)
            }else{
              if(!is.na(df$m_time2_pain_standardized[i])){
                v = c(v, df$m_time2_pain_standardized[i])
                d = c(d, 2)
                t = c(t, 2)
              }else{
                if(!is.na(df$m_time1_pain_standardized[i])){
                  v = c(v, df$m_time1_pain_standardized[i])
                  d = c(d, 1)
                  t = c(t, 1)
                }else{
                  v = c(v, NA)
                  d = c(d, NA)
                  t = c(t, NA)
                }
              }
            }
          }
        }
      }
    }
  }
}
eval(parse(text=paste("m_week",week,"_pain_standardized = v",sep="")))
eval(parse(text=paste("exact_day_week",week,"_pain_standardized = d",sep="")))
eval(parse(text=paste("timepoint_in_df_week",week,"_pain_standardized = t",sep="")))
sum(is.na(m_week3_pain_standardized))
abc = cbind(m_week3_pain_standardized, exact_day_week3_pain_standardized, df$study_ID, timepoint_in_df_week3_pain_standardized)
def = data.frame(study_ID = df$study_ID, day_pain_measure = exact_day_week3_pain_standardized)
sid = vector()
day = vector()
aut = vector()
for (study_ID in unique(def$study_ID)){
  sid = c(sid, study_ID)
  aut = c(aut, df$author[which(df$study_ID==study_ID)][1])
  day = c(day, def$day_pain_measure[which(def$study_ID==study_ID)][1])
}
def = cbind(sid, aut, day)
colnames(def) = c("Study", "Author", "Measurement day")

sum(is.na(m_week3_pain_standardized))
studyID = df$study_ID
studies.week3 = unique(studyID[which(!is.na(v))])
list_timepoints_pain = list()
for (studyID in unique(abc[,3])){
  if (is.na(abc[which(abc[,3]==studyID), 2][1])){
    next
  }
  list_timepoints_pain[[studyID]] = abc[which(abc[,3]==studyID),4][1]
}
df.week3 = df[which(df$study_ID%in%studies.week3),]

def = def[which(def[,1]%in%studies.week3),]
#saveRDS(def, "results/DRMA_week3_exactMeasurementDays")

# combine arms.  
combine_groups_mean = function(n1, m1, n2, m2){
  return((n1*m1+n2*m2)/(n1+n2))
}
combine_groups_sd = function(n1,  m1, n2, m2, sd1, sd2){
  return(sqrt(((n1-1)*sd1**2+(n2-1)*sd2**2+(n1*n2)/(n1+n2)*(m1**2+m2**2-2*m1*m2))/(n1+n2-1)))
}

# study 13 has twice ketamine at same dose -> treat them as duplicates
df.week3$agent[which(((df.week3$study_ID=="13")+(df.week3$cumulative_dose_IV_equivalent==0.5))==2)] = "ketamine_05"
l_dup = list()
for (studyID in unique(df.week3$study_ID)){
  abc = df.week3$agent[which(df.week3$study_ID==studyID)]
  abc = abc[which(abc!="ketamine")]
  if (sum(duplicated(abc))>0){
    l_dup[[studyID]] = unique(abc[which(duplicated(abc))])
  }else{
    next
  }
}
treat = vector()
mean = vector()
sd = vector()
n = vector()
dose = vector()
studlab = vector()
baseline_mean = vector()
baseline_sd = vector()
for (studyID in unique(df.week3$study_ID)){
  rel_df = df.week3[which(df.week3$study_ID==studyID),]
  timepoint = list_timepoints_pain[[studyID]]
  if (studyID%in%names(l_dup)){
    duplicatedAgents = l_dup[[studyID]]
    otherAgents = setdiff(unique(rel_df$agent), duplicatedAgents)
    for (i in 1:length(duplicatedAgents)){
      duplicatedAgent = duplicatedAgents[i]
      agent = duplicatedAgent
      df_agent = rel_df[which(rel_df$agent==duplicatedAgent),]
      for (j in 1:(nrow(df_agent)-1)){
        if (j == 1){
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
          comb_baseline = combine_groups_mean(df_agent[j, "sample_size_baseline"][[1]],
                                              df_agent[j,"m_baseline_pain_standardized"][[1]],
                                              df_agent[j+1, "sample_size_baseline"][[1]],
                                              df_agent[j+1,"m_baseline_pain_standardized"][[1]])
          comb_sd_baseline = combine_groups_sd(df_agent[j, "sample_size_baseline"][[1]],
                                               df_agent[j,"m_baseline_pain_standardized"][[1]],
                                               df_agent[j+1, "sample_size_baseline"][[1]],
                                               df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                               df_agent[j, "SD_baseline_pain_standardized"][[1]],
                                               df_agent[j+1, "SD_baseline_pain_standardized"][[1]])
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
          comb_baseline = combine_groups_mean(comb_n, comb_baseline,
                                              df_agent[j+1, "sample_size_baseline"][[1]],
                                              df_agent[j+1,"m_baseline_pain_standardized"][[1]])
          comb_sd_baseline = combine_groups_sd(comb_n, comb_baseline,
                                               df_agent[j+1, "sample_size_baseline"][[1]],
                                               df_agent[j+1,"m_baseline_pain_standardized"][[1]],
                                               comb_sd_baseline,
                                               df_agent[j+1, "SD_baseline_pain_standardized"][[1]])
        }
      }
      mean = c(mean, comb_mu)
      sd = c(sd, comb_sd)
      n = c(n, comb_n)
      studlab = c(studlab, studyID)
      treat = c(treat, agent)
      dose = c(dose, df_agent[1,"cumulative_dose_IV_equivalent"][[1]]) 
      baseline_mean = c(baseline_mean, comb_baseline)
      baseline_sd = c(baseline_sd, comb_sd_baseline)
    }
    if (length(otherAgents)>0){ # this is ketamine or not
      for (i in 1:length(otherAgents)){
        agent = otherAgents[i]
        df_agent = rel_df[which(rel_df$agent==agent),]
        mean = c(mean, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")][[1]])
        sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")][[1]])
        n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")][[1]])
        studlab = c(studlab, rep(studyID, nrow(df_agent)))
        treat = c(treat, rep(agent, nrow(df_agent)))
        dose = c(dose, df_agent[,"cumulative_dose_IV_equivalent"][[1]])
        baseline_mean = c(baseline_mean, df_agent[,"m_baseline_pain_standardized"][[1]])
        baseline_sd = c(baseline_sd, df_agent[,"SD_baseline_pain_standardized"][[1]])
      }
    }else{
      next
    }
  }else{ # no duplicate treatments in study
    agents = unique(rel_df$agent)
    for (agent in agents){
      df_agent = rel_df[which(rel_df$agent==agent),]
      mean = c(mean, df_agent[,paste("m_time",timepoint,"_pain_standardized", sep="")])
      sd = c(sd, df_agent[,paste("SD_time",timepoint,"_pain_standardized", sep="")])
      n = c(n, df_agent[,paste("sample_size_time",timepoint, sep="")])
      studlab = c(studlab, rep(studyID, nrow(df_agent)))
      treat = c(treat, rep(agent, nrow(df_agent)))
      dose = c(dose, df_agent[,"cumulative_dose_IV_equivalent"])
      baseline_mean = c(baseline_mean, df_agent[,"m_baseline_pain_standardized"])
      baseline_sd = c(baseline_sd, df_agent[,"SD_baseline_pain_standardized"])
    }
  }
}
sd[which(is.na(sd))]=mean(sd, na.rm=TRUE)# impute sd for 14b, 2
baseline_sd[which(is.na(baseline_sd))]= mean(baseline_sd, na.rm=TRUE)# impute sd for 14b, 2
data_dose = data.frame(treat = treat, n=n, mean=mean, sd=sd, studlab=studlab, dose=dose,
                 baseline_mean=baseline_mean, baseline_sd=baseline_sd)
data_dose$treat[which(data_dose$treat=="ketamine_05")] = "ketamine"

crossover_adjustment = function(s1, s0, rho){
  sqrt((s1**2+s0**2-2*rho*s1*s0)/(s1**2+s0**2))
}

rho_=0.85
old_sds = data_dose$sd
adjusted_sds = vector()
for (studyID in unique(data_dose$studlab)){
  if (!(studyID%in%c("9", "11", "13", "14b", "17"))){
    next
  }
  rel_df = data_dose[which(data_dose$studlab==studyID),]
  if (nrow(rel_df > 2)){
    adjusted_sds = vector()
    adjsuted_sds = c(adjusted_sds, 0) # initialized baseline arm at 0
    a_baseline_arm = vector()
    for (j in 2:(nrow(rel_df))){
      a = crossover_adjustment(rel_df$sd[j], rel_df$sd[1], rho_)
      adjusted_sds = c(adjusted_sds, a*rel_df$sd[j])
      a_baseline_arm = c(a_baseline_arm, a)
    }
    adjusted_sds[1] = prod(a_baseline_arm)**(1/length(a_baseline_arm))*rel_df$sd[1]
    data_dose$sd[which(data_dose$studlab==studyID)]=adjusted_sds
  }else{
    a = crossover_adjustment(rel_df$sd[1], rel_df$sd[2], rho_)
    adjusted_sds = rel_df$sd * a
    data_dose$sd[which(data_dose$studlab==studyID)]=adjusted_sds
  }
}

plot(data_dose$sd, old_sds, col=data_dose$studlab%in%c("9", "11", "13", "14b", "17")+1)

library(rms)
knots = quantile(data_dose$dose[which(data_dose$dose>0)], c(0.25, 0.5, 0.75)) #main analysis
#knots = quantile(data_dose$dose[which(data_dose$dose>0)], c(0.1, 0.5, 0.9)) #sensitivity analysis
mod = dosresmeta(formula = mean ~ rcs(dose, knots), id = studlab,
           sd = sd, n = n, covariance = "smd", data = data_dose, proc="1stage",
           control = list(maxiter=1000))
summary(mod)
dataPred <- data.frame(dose = seq(0,20,by=0.1))
credible.intervals = predict(mod, dataPred)
X_new = rcs(seq(0,20,by=0.1), knots)
X_new = matrix(data=X_new, ncol=2)
v_random = mod$Psi+mod$vcov
PI_l = t(mod$coefficients%*%t(X_new)-1.96*sqrt(diag((X_new%*%v_random)%*%t(X_new))))
PI_u = t(mod$coefficients%*%t(X_new)+1.96*sqrt(diag((X_new%*%v_random)%*%t(X_new))))

#saveRDS(data_dose, "results/data_dose_knots010509.RDS")
#saveRDS(mod,"results/doseModel_knots010509.RDS")

df.intervals = data.frame(dose = seq(0,20,by=0.1), ci_l = credible.intervals[,4], est = credible.intervals[,3], 
                          ci_u = credible.intervals[,5], pi_u = PI_u, pi_l = PI_l)
data_dose$se = data_dose$sd/sqrt(data_dose$n)

cb_17_colors <- c(
  "#004949", "#009292", "#FF6DB6", "#FFB6DB", 
  "#490092", "#006EDB", "#B66DFF", "#6DB6FF", 
  "#B3DBFF", "#920000", "#924900", "#DB6D00", 
  "#24FF24", "#DDAA00", "#494949", "#929292",
  "#660033"
)
names(cb_17_colors) = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10",
                        "11", "12", "13", "14b", "15", "16", "17")

data_dose$colors = cb_17_colors[data_dose$studlab]
mean_difference = data_dose$mean-data_dose$baseline_mean

p.week3 = ggplot(data_dose, aes(x = dose, y = mean_difference, group = studlab, color = studlab)) +
  geom_line() + 
  geom_point(aes(size = se * 10), alpha = 0.5) +
  geom_text(aes(label = studlab), vjust = -1, show.legend = FALSE) + 
  labs(
    x = "Dose",
    y = "Mean difference",
    color = "Study ID",
    size = "SE"
  ) +
  theme_minimal() + coord_cartesian(ylim=c(-7,2)) +
  theme(
    legend.text = element_text(size = 8),      # Shrink item labels
    legend.title = element_text(size = 9),     # Shrink title
    legend.key.size = unit(0.4, "cm")          # Shrink the symbol boxes
  ) +
  scale_color_manual(values = cb_17_colors) +
  geom_line(data = df.intervals, aes(x = dose, y = est, group = 1), color = "black", linewidth = 1) + 
  geom_line(data = df.intervals, aes(x = dose, y = ci_u, group = 1), color = "blue", linetype = "dashed") +
  geom_line(data = df.intervals, aes(x = dose, y = ci_l, group = 1), color = "blue", linetype = "dashed") +
  geom_line(data = df.intervals, aes(x = dose, y = pi_u, group = 1), color = "red", linetype = "dotted") +
  geom_line(data = df.intervals, aes(x = dose, y = pi_l, group = 1), color = "red", linetype = "dotted")
p.week3
p.week3b = ggplot(data_dose, aes(x = dose, y = mean_difference, group = studlab, color = studlab)) +
  geom_line() + 
  geom_point(aes(size = se * 10), alpha = 0.5) +
  geom_text(aes(label = studlab), vjust = -1, show.legend = FALSE) + 
  labs(
    x = "Dose",
    y = "Mean difference",
    color = "Study ID",
    size = "SE"
  ) +
  theme_minimal() + coord_cartesian(ylim=c(-4,1), xlim=c(0,5)) +
  theme(
    legend.text = element_text(size = 8),      # Shrink item labels
    legend.title = element_text(size = 9),     # Shrink title
    legend.key.size = unit(0.4, "cm")          # Shrink the symbol boxes
  )+
  scale_color_manual(values = cb_17_colors)+
  geom_line(data = df.intervals, aes(x = dose, y = est, group = 1), color = "black", linewidth = 1) + 
  geom_line(data = df.intervals, aes(x = dose, y = ci_u, group = 1), color = "blue", linetype = "dashed") +
  geom_line(data = df.intervals, aes(x = dose, y = ci_l, group = 1), color = "blue", linetype = "dashed") +
  geom_line(data = df.intervals, aes(x = dose, y = pi_u, group = 1), color = "red", linetype = "dotted") +
  geom_line(data = df.intervals, aes(x = dose, y = pi_l, group = 1), color = "red", linetype = "dotted")
p.week3b

#ggsave("figsSwv/dose_plot_week3_middleConversion_PI.jpeg", plot=p.week3, device="jpeg")
#ggsave("figsSwv/dose_plot_week3b_middleConversion_PI.jpeg", plot=p.week3b, device="jpeg")

#l_plots = list("pweek3" = p.week3, "pweek3b" = p.week3b)

#saveRDS(p.week3, "results/dose_plot_week3_lowConversion.RDS")







# tolerability ----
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
tol_mat = cbind(df$study_ID, df$author, df$agent, df$cumulative_dose_IV_equivalent, df$tolerability,
      round(df$tolerability/df$n_tolerability,2))
tol_mat = tol_mat[which(!is.na(tol_mat[,5])),]
xtable(tol_mat)
#saveRDS(tol_mat, "results/tolerability_mat.rds")

## rare outcomes MA ----
# rare outcomes MA of ketamine against pain:inactive & psycho-inactive
# studies: 1, 2, 5, 6, 10, 11, 12, 13, 15, 16. due NA: 17, 14b, 9, 3, due no P:I PSY:I: 4, 7, 8, 14a
df = df[which((df$study_ID%in%c("1", "2", "5", "6", "10", "11", "12", "13", "15", "16"))),]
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
tolerability = vector()
n_tolerability = vector()
studlab = vector()
for (studyID in unique(df$study_ID)){
  rel_df = df[which(df$study_ID==studyID),]
  if (studyID%in%names(l_dup)){
    duplicatedAgents = l_dup[[studyID]]
    otherAgents = setdiff(unique(rel_df$agent), duplicatedAgents)
    for (agent in duplicatedAgents){
      treat = c(treat, agent)
      tolerability = c(tolerability, sum(rel_df$tolerability[which(rel_df$agent==agent)]))
      n_tolerability = c(n_tolerability, sum(rel_df$n_tolerability[which(rel_df$agent==agent)]))
      studlab = c(studlab, studyID)
    }
    for (agent in otherAgents){
      treat = c(treat, agent)
      tolerability = c(tolerability, rel_df$tolerability[which(rel_df$agent==agent)])
      n_tolerability = c(n_tolerability, rel_df$n_tolerability[which(rel_df$agent==agent)])
      studlab = c(studlab, studyID)
    }
  }else{
    agents = rel_df$agent
    for (agent in agents){
      treat = c(treat, agent)
      tolerability = c(tolerability, rel_df$tolerability[which(rel_df$agent==agent)])
      n_tolerability = c(n_tolerability, rel_df$n_tolerability[which(rel_df$agent==agent)])
      studlab = c(studlab, studyID)
    }
  }
}
data_tol = data.frame(studlab=studlab, treat=treat, r=tolerability, n=n_tolerability)
data_tol = data_tol[which(data_tol$treat%in%c("ketamine", "pain-inactive & psycho-inactive")),]
data_tol$treat = as.factor(data_tol$treat)
data_tol$treat = as.numeric(data_tol$treat)-1
data_tol$studlab = as.factor(data_tol$studlab)
data_tol$studlab = as.numeric(data_tol$studlab)
# I am using a betabinomial regression with random treatment effects. This is a random effects MA for rare events
library(gamlss)
fit = gamlss(cbind(r, n-r) ~ treat + (treat | studlab), data=data_tol, family=BB(mu.link="logit"))
summary(fit)
# here the same with a binomial model
summary(gamlss(cbind(r, n-r) ~ treat + (treat | studlab), data=data_tol, family=BI()))
summary(gamlss(cbind(r, n-r) ~ treat, data=data_tol, family=BI()))
# It all does not work, we should just qualitatively summarize the data for tolerability











