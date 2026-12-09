#################################################################################################################
################## script: LINEAR MIXED EFFECT (LME) ANALYSIS FOR CORTFUNC PROJECT (ADNI STUDY) #################
################################################# content #######################################################


### assumption checks (linearity, random effects); CI level definition
#
#
### LME analysis of the influence on change in hippocampal volume
#     - model 1: unadjusted
#     - model 2: adjusted for sex, age, systolic blood pressure, and APOE status
#     - save model comparison
#
## visualizing model diagnostics
#
#
#
### calculating the same LME models for supplementary material:
#     * influence on change in hippocampal volume for Abeta+/t-tau+ subsample
#     * influence on change in volume of other brain regions (total sample): 
#       fusiform, entorhinal, middle temporal, lateral and medial orbitofrontal
#
#
### script author: René Mauer, Silke White
#####################################################################################################################




#####################################################################################################################
##################################### R packages and data import ####################################################
#####################################################################################################################



# load R packages
library( package = "dplyr" )
library( package = "nlme" )
library(sjPlot)


# set working directory
setwd( "~/Documents/10_Wirthlab/02_CORTFUNC/02_data" )

# pull data
tbl_data <- readRDS( file = "2022-10-22_data_CORTFUNC_sample.rds" )




#####################################################################################################################
########################### assumption check and level of confidence definition #####################################
#####################################################################################################################


# check assumptions on linearity and random effects
ggplot( data = tbl_data[ 1:168 , ] , mapping = aes( x = Month_bl , y = Hippocampus_rel_change , colour = as.factor( x = RID ) ) ) + 
  geom_point( size = 2 ) + # change size and colour
  geom_smooth( method = 'lm' , formula = y ~ x , se = FALSE )


# define level of confidence
CI_level = 0.95





###################################################################################################################################
############################## influence on change of hippocampal volume ##########################################################
###################################################################################################################################


# apply linear mixed model 1 (unadjusted)
fit_Hippocampus1 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = Hippocampus_rel_change ~ Hippocampus_bl_normICV + CORTISOL_bl_binary * Month_bl,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )


# show summary of model
fit_Hippocampus1 %>% summary()



# apply linear mixed model 2 (adjusted)
fit_Hippocampus2 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = Hippocampus_rel_change ~ Hippocampus_bl_normICV + CORTISOL_bl_binary * Month_bl  + AGE + PTGENDER + SYS_bl + APOE4 ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )
  

# show summary of model
fit_Hippocampus2 %>% summary()




tab_model(fit_Hippocampus1, fit_Hippocampus2)

# set working directory
setwd( "~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/03_result_tables/02_linear_mixed_effects_models" )


# summary model comparison

tab_model(fit_Hippocampus1, fit_Hippocampus2,
          show.aic = TRUE, show.loglik = TRUE, show.obs = TRUE, 
          show.re.var = FALSE, show.icc = FALSE, show.r2 = FALSE,
          collapse.ci = TRUE, show.std = TRUE,
          #intercept.bottom = FALSE, intercept.top = FALSE,
          p.style = "numeric_stars",
          title = "relative hippocampal volume change ",
          dv.labels = c("model 1" ,"model 2"),
          #order = c(1,2,7,3,4,5,6,7,9),
          pred.labels = c("intercept",
                          "baseline hippocampal volume (mm^3) ",
                          "Cortisol (low)" ,
                          "Time (months)",
                          "Cortisol (low) * time",
                          "Age", 
                          "Sex (male)", 
                          "Systolic bp",
                          "APOE4 (E4+)"),
          file = "20221023_LME_HippoVol.html")







############################################################################################################
################################### Modell Diagnostic:######################################################
############################################################################################################

######################### https://www.ssc.wisc.edu/sscc/pubs/MM/MM_DiagInfer.html #########################

plot(fit_Hippocampus1)
qqnorm(resid(fit_Hippocampus1))
qqline(resid(fit_Hippocampus1))

plot(fit_Hippocampus2)
qqnorm(resid(fit_Hippocampus2))
qqline(resid(fit_Hippocampus2))










###################################################################################################################################
###################################################################################################################################
################################################# Supplement ######################################################################
###################################################################################################################################
###################################################################################################################################



###################################################################################################################################
################## influence on change of hippocampal volume (t-tau positiv and Abeta positiv) ####################################
###################################################################################################################################

fit_Hippocampus_tau_abeta1 <- 
  tbl_data %>% 
  filter( TAU_binary == "Tau+" & ABETA_binary == "Ab+" ) %>% 
  lme( data = . ,
       fixed = Hippocampus_rel_change ~ Hippocampus_bl_normICV + CORTISOL_bl_binary * Month_bl,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit ,
       control = list( msMaxIter = 1000 , msMaxEval = 1000 , sing.tol = 1e-20 ) )


# show summary of model
fit_Hippocampus_tau_abeta1 %>% summary()



fit_Hippocampus_tau_abeta2 <- 
  tbl_data %>% 
  filter( TAU_binary == "Tau+" & ABETA_binary == "Ab+" ) %>% 
  lme( data = . ,
       fixed = Hippocampus_rel_change ~ Hippocampus_bl_normICV + CORTISOL_bl_binary * Month_bl + AGE + PTGENDER + SYS_bl + APOE4 ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit ,
       control = list( msMaxIter = 1000 , msMaxEval = 1000 , sing.tol = 1e-20 ) )


# show summary of model
fit_Hippocampus_tau_abeta2 %>% summary()



tab_model(fit_Hippocampus_tau_abeta1, fit_Hippocampus_tau_abeta2)

# set working directory
setwd( "~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/03_result_tables/02_linear_mixed_effects_models" )


# summary model comparison

tab_model(fit_Hippocampus_tau_abeta1, fit_Hippocampus_tau_abeta2,
          show.aic = TRUE, show.loglik = TRUE, show.obs = TRUE, 
          show.re.var = FALSE, show.icc = FALSE, show.r2 = FALSE,
          collapse.ci = TRUE, show.std = TRUE,
          #intercept.bottom = FALSE, intercept.top = FALSE,
          p.style = "numeric_stars",
          title = "relative hippocampal volume change _ tau-abeta-positive ",
          dv.labels = c("model 1" ,"model 2"),
          #order = c(1,2,7,3,4,5,6,7,9),
          pred.labels = c("intercept",
                          "baseline hippocampal volume (mm^3) ",
                          "Cortisol (low)" ,
                          "Time (months)",
                          "Cortisol (low) * time",
                          "Age", 
                          "Sex (male)", 
                          "Systolic bp",
                          "APOE4 (E4+)"),
          file = "20221023_LME_HippoVol_tau_abeta_V1.html")


###################################################################################################################################
#################################### influence on change of entorhinal volume #####################################################
###################################################################################################################################

# apply linear mixed model
fit_Entorhinal1 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = Entorhinal_rel_change ~ Entorhinal_bl_normICV + CORTISOL_bl_binary * Month_bl ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit ,
       control = list( msMaxIter = 1000 , msMaxEval = 1000 , sing.tol = 1e-20 ) )


# show summary of model
fit_Entorhinal1 %>% summary()


# apply linear mixed model
fit_Entorhinal2 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = Entorhinal_rel_change ~ Entorhinal_bl_normICV + CORTISOL_bl_binary * Month_bl + AGE + PTGENDER + SYS_bl + APOE4 ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit ,
       control = list( msMaxIter = 1000 , msMaxEval = 1000 , sing.tol = 1e-20 ) )


# show summary of model
fit_Entorhinal2 %>% summary()


# save
tab_model(fit_Entorhinal1, fit_Entorhinal2,
          show.aic = TRUE, show.loglik = TRUE, show.obs = TRUE, 
          show.re.var = FALSE, show.icc = FALSE, show.r2 = FALSE,
          collapse.ci = TRUE, #show.std = TRUE,
          #intercept.bottom = FALSE, intercept.top = FALSE,
          p.style = "numeric_stars",
          title = "relative Entorhinal volume change",
          dv.labels = c("model 1" ,"model 2"),
          #order = c(1,2,7,3,4,5,6,7,9),
          pred.labels = c("intercept",
                          "baseline Entorhinal volume (mm^3) ",
                          "Cortisol (low)" ,
                          "Time (months)",
                          "Cortisol (low) * time",
                          "Age", 
                          "Sex (male)", 
                          "Systolic bp",
                          "APOE4 (E4+)"),
          file = "20221023_LME_Entorhinal_V2.html")

###################################################################################################################################
######################################### influence on change of fusiform volume ##################################################
###################################################################################################################################

# apply linear mixed model 1
fit_Fusiform1 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = Fusiform_rel_change ~ Fusiform_bl_normICV + CORTISOL_bl_binary * Month_bl,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )


# show summary of model
fit_Fusiform1 %>% summary()




# apply linear mixed model 2
fit_Fusiform2 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = Fusiform_rel_change ~ Fusiform_bl_normICV + CORTISOL_bl_binary * Month_bl + AGE + PTGENDER + SYS_bl + APOE4 ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )


# show summary of model
fit_Fusiform2 %>% summary()


# save
tab_model(fit_Fusiform1, fit_Fusiform2,
          show.aic = TRUE, show.loglik = TRUE, show.obs = TRUE, 
          show.re.var = FALSE, show.icc = FALSE, show.r2 = FALSE,
          collapse.ci = TRUE, #show.std = TRUE,
          #intercept.bottom = FALSE, intercept.top = FALSE,
          p.style = "numeric_stars",
          title = "relative Fusiform volume change",
          dv.labels = c("model 1" ,"model 2"),
          #order = c(1,2,7,3,4,5,6,7,9),
          pred.labels = c("intercept",
                          "baseline Fusiform volume (mm^3) ",
                          "Cortisol (low)" ,
                          "Time (months)",
                          "Cortisol (low) * time",
                          "Age", 
                          "Sex (male)", 
                          "Systolic bp",
                          "APOE4 (E4+)"),
          file = "20221023_LME_Fusiform_V2.html")


###################################################################################################################################
############################### influence on change of middle temporal volume #####################################################
###################################################################################################################################

# apply linear mixed model 1
fit_MidTemp1 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = MidTemp_rel_change ~ MidTemp_bl_normICV + CORTISOL_bl_binary * Month_bl + MidTemp_bl_normICV,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit ,
       control = list( msMaxIter = 1000 , msMaxEval = 1000 , sing.tol = 1e-20 ) )


# show summary of model
fit_MidTemp1 %>% summary()





# apply linear mixed model 2
fit_MidTemp2 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = MidTemp_rel_change ~ MidTemp_bl_normICV + CORTISOL_bl_binary * Month_bl + MidTemp_bl_normICV + AGE + PTGENDER + SYS_bl + APOE4 ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit ,
       control = list( msMaxIter = 1000 , msMaxEval = 1000 , sing.tol = 1e-20 ) )


# show summary of model
fit_MidTemp2 %>% summary()


# save
tab_model(fit_MidTemp1, fit_MidTemp2,
          show.aic = TRUE, show.loglik = TRUE, show.obs = TRUE, 
          show.re.var = FALSE, show.icc = FALSE, show.r2 = FALSE,
          collapse.ci = TRUE, #show.std = TRUE,
          #intercept.bottom = FALSE, intercept.top = FALSE,
          p.style = "numeric_stars",
          title = "relative middle temporal volume change",
          dv.labels = c("model 1" ,"model 2"),
          #order = c(1,2,7,3,4,5,6,7,9),
          pred.labels = c("intercept",
                          "baseline MidTemp volume (mm^3) ",
                          "Cortisol (low)" ,
                          "Time (months)",
                          "Cortisol (low) * time",
                          "Age", 
                          "Sex (male)", 
                          "Systolic bp",
                          "APOE4 (E4+)"),
          file = "20221023_LME_MidTemp_V2.html")


###################################################################################################################################
############################ influence on change of lateral orbitofrontal volume ##################################################
###################################################################################################################################

# apply linear mixed model 1
fit_LatOrbitoFrontal1 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = LatOrbitoFrontal_rel_change ~ LatOrbitoFrontal_bl_normICV + CORTISOL_bl_binary * Month_bl,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )


# show summary of model
fit_LatOrbitoFrontal1 %>% summary()





# apply linear mixed model 2
fit_LatOrbitoFrontal2 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = LatOrbitoFrontal_rel_change ~ LatOrbitoFrontal_bl_normICV + CORTISOL_bl_binary * Month_bl + AGE + PTGENDER + SYS_bl + APOE4 ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )


# show summary of model
fit_LatOrbitoFrontal2 %>% summary()



# save
tab_model(fit_LatOrbitoFrontal1, fit_LatOrbitoFrontal2,
          show.aic = TRUE, show.loglik = TRUE, show.obs = TRUE, 
          show.re.var = FALSE, show.icc = FALSE, show.r2 = FALSE,
          collapse.ci = TRUE, #show.std = TRUE,
          #intercept.bottom = FALSE, intercept.top = FALSE,
          p.style = "numeric_stars",
          title = "relative LatOrbitoFrontal volume change",
          dv.labels = c("model 1" ,"model 2"),
          #order = c(1,2,7,3,4,5,6,7,9),
          pred.labels = c("intercept",
                          "baseline LatOrbitoFrontal volume (mm^3) ",
                          "Cortisol (low)" ,
                          "Time (months)",
                          "Cortisol (low) * time",
                          "Age", 
                          "Sex (male)", 
                          "Systolic bp",
                          "APOE4 (E4+)"),
          file = "20221023_LME_LatOrbitoFrontal_V2.html")





###################################################################################################################################
############################ influence on change of medial orbitofrontal volume ###################################################
###################################################################################################################################


# apply linear mixed model 1
fit_MedOrbitoFrontal1 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = MedOrbitoFrontal_rel_change ~ MedOrbitoFrontal_bl_normICV + CORTISOL_bl_binary * Month_bl,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )


# show summary of model
fit_MedOrbitoFrontal1 %>% summary()




# apply linear mixed model 2
fit_MedOrbitoFrontal2 <- 
  tbl_data %>% 
  lme( data = . ,
       fixed = MedOrbitoFrontal_rel_change ~ MedOrbitoFrontal_bl_normICV + CORTISOL_bl_binary * Month_bl + AGE + PTGENDER + SYS_bl + APOE4 ,
       random = ~ ( 1 + Month_bl ) | RID ,
       method = "REML" ,
       na.action = na.omit )


# show summary of model
fit_MedOrbitoFrontal2 %>% summary()



# save
tab_model(fit_MedOrbitoFrontal1, fit_MedOrbitoFrontal2,
          show.aic = TRUE, show.loglik = TRUE, show.obs = TRUE, 
          show.re.var = FALSE, show.icc = FALSE, show.r2 = FALSE,
          collapse.ci = TRUE, #show.std = TRUE,
          #intercept.bottom = FALSE, intercept.top = FALSE,
          p.style = "numeric_stars",
          title = "relative MedOrbitoFrontal volume change",
          dv.labels = c("model 1" ,"model 2"),
          #order = c(1,2,7,3,4,5,6,7,9),
          pred.labels = c("intercept",
                          "baseline MedOrbitoFrontal volume (mm^3) ",
                          "Cortisol (low)" ,
                          "Time (months)",
                          "Cortisol (low) * time",
                          "Age", 
                          "Sex (male)", 
                          "Systolic bp",
                          "APOE4 (E4+)"),
          file = "20221023_LME_MedOrbitoFrontal_V2.html")





