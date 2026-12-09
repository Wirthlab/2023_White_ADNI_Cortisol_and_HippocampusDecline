#################################################################################################################
######################### script: SURVIVAL ANALYSIS FOR CORTFUNC PROJECT (ADNI STUDY) ########################
################################################# content #######################################################


### creation of dataset for survival analysis
#
### definition of confidence level and reference groups for predictor variables
#
### Cox proportional-hazard regression analysis of influence of 
#       cortisol levels and hippocampal volume on disease progression (MCI -> AD)
#        - unadjusted model
#        - model adjusted for sex, age, systolic blood pressure, and APOE status
#        - save model comparison
#
### calculation of a cox regression model of the four interaction risk groups:
#     hvlarge/cortlow, hvlarge/corthigh, hvsmall/cortlow, hvsmall/corthigh
#     - visualization through Forest plot
#
#
#### supplementary material
#     * Cox proportional-hazard regression analysis (as above) for Abeta+/t-tau+ subsample
#     * creation of Kaplan-Meier curves for
#                                           - hippcampal volume groups
#                                           - cortisol groups
#                                           - hippocampus-cortisol interaction groups
#       --> group comparison by log-rank tests, applying Bonferroni correction for interaction groups
#       --> combination of Kaplan-meier-plots


### script authors: René Mauer, Silke White
#####################################################################################################################


#####################################################################################################################
##################################### R packages and data import ####################################################
#####################################################################################################################



# load R packages
library( package = "dplyr" )
library( package = "survival" )
library( package = "survminer" )
library(ggplot2)
library(sjPlot)
library(xlsx)

# set working directory
setwd( "~/Documents/10_Wirthlab/02_CORTFUNC/02_data" )

# pull data
tbl_data <- readRDS( file = "2022-10-22_data_CORTFUNC_sample.rds" )





#####################################################################################################################
################################ creation of dataset for survival analysis ##########################################
#####################################################################################################################

### Note:
# RID 429 has an inconsitancy in dementia diagnosis status (once AD, before and after MCI)
# this participanct will therefore be removed for survival analysis
tbl_data <- tbl_data %>% filter( RID != 429 )


# prior to survival analysis, the dataset needs to be formated
# there must be only one row per participant, as otherwise each row will be handled as independent participant

# the resulting data set must contain following information:
#   - participant
#   - time (in months) from bl to the first visit with AD diagnosis (event) or to the most recent visit for censored cases
#   - status of event or censored case



# create censored dataset: only last row of each RID with event 0 is needed
tbl_event0 <- 
  tbl_data %>% 
  filter( event == 0 ) %>% 
  group_by( RID ) %>% 
  slice_tail( n = 1 )

# create event dataset: only first row of each RID with event 1 is needed
tbl_event1 <- 
  tbl_data %>% 
  filter( event == 1 ) %>% 
  group_by( RID ) %>% 
  slice_head( n = 1 )

# merge both data sets (censored,event)
# if there exist two rows of a patient then use status 1
tbl_data_survival <- 
  bind_rows( tbl_event0 , tbl_event1 ) %>% 
  arrange( RID , Month_bl ) %>% 
  slice_tail( n = 1 )



#####################################################################################################################
#####################################################################################################################
############################################# SURVIVAL ANALYSIS #####################################################
#####################################################################################################################
#####################################################################################################################


# the influence of cortisol levels and hippocampal volume on disease progression (MCI -> AD)
# ... is to be analysed (via Kaplan-Meier-estimator, Cox regression (and Forest plots) )


# set confidence intervals 
CI_level = 0.95


#### define reference groups

tbl_data_survival$Hippocampus_bl_binary <- factor(tbl_data_survival$Hippocampus_bl_binary, levels = c ("large", "small"))
tbl_data_survival$CORTISOL_bl_binary <- factor(tbl_data_survival$CORTISOL_bl_binary, levels = c ("low", "high"))
tbl_data_survival$PTGENDER <- factor(tbl_data_survival$PTGENDER, levels = c ("Female" , "Male"))


#####################################################################################################################
####################################### Cox proportional-hazard #####################################################
######################################### Regression analysis #######################################################
#####################################################################################################################



### model 1
fit_cox1 <-
  tbl_data_survival %>%
  coxph( formula = Surv( time = Month_bl ,
                         event = event ,
                         type = "right" ) ~ Hippocampus_bl_binary * CORTISOL_bl_binary)

# summary of results
fit_cox1 %>% summary()


### model 2
fit_cox2 <-
  tbl_data_survival %>%
  coxph( formula = Surv( time = Month_bl ,
                         event = event ,
                         type = "right" ) ~ Hippocampus_bl_binary * CORTISOL_bl_binary + AGE + PTGENDER + SYS_bl  + APOE4)


# summary of results
fit_cox2 %>% summary()



tab_model(fit_cox1, fit_cox2)


setwd( "~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/03_result_tables/04_cox_models" )


# summary model comparison

stargazer::stargazer(fit_cox1, fit_cox2,
                     no.space=FALSE,
                     # omit.stat=c("LL" , "ser","f"), 
                     ci=TRUE, ci.level=0.95, ci.separator = " | ",
                     align = TRUE,
                     digits = 2,
                     font.size = "large",
                     single.row = FALSE,
                     keep.stat = c("n","rsq", "ll"),
                     # order=c(1,2,7,3,4,5,6),
                     column.labels=c("cox model 1", "cox model 2"),
                     model.names = FALSE,
                     model.numbers = FALSE,
                     dep.var.caption="months until progression to dementia",
                     dep.var.labels="",
                     covariate.labels=c("Hippocampus (small)",
                                        "Cortisol (high)",
                                        "Hippocampus (small) * Cortisol (high)", 
                                        "Age", 
                                        "Sex (female)",
                                        "Systolic bp",
                                        "APOE4 status (E4+)"),
                     type = 'html', out = "20221024_cox-models.html")





#####################################################################################################################
################################## Cox-Regression _ Forest plot #####################################################
#####################################################################################################################



###### Cox-Regression
fit_cox <- 
  tbl_data_survival %>% 
  coxph( formula = Surv( time = Month_bl , 
                         event = event , 
                         type = "right" ) ~ CortByHip )


# summary of results
fit_cox %>% summary()




###### Forest plot
forest_plot_fit_cox <- tbl_data_survival %>% ggforest( model = fit_cox , main = "" , fontsize = 1.7 )
forest_plot_fit_cox


setwd("~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/02_plots/04_Survival_analysis-CoxProportionalHazardRatio")

svg(file='forestplot1.svg') # Open SVG device with specific file name
forest_plot_fit_cox # Plot the forest
dev.off() 

forest_plot_fit_cox %>% 
  ggsave( plot = . ,
          filename = paste0( Sys.Date() , "_figure4" , ".png" ) ,
          device = "png" ,
          path = "~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/02_plots/04_Survival_analysis-CoxProportionalHazardRatio" ,
          width = 1024 , 
          height = 364 , 
          units = "px" ,
          dpi = 72 )





###################################################################################################################################
###################################################################################################################################
################################################# Supplement ######################################################################
###################################################################################################################################
###################################################################################################################################



###########################################################################################################################
################## influence on clinical progression (t-tau positiv and Abeta positiv) ####################################
###########################################################################################################################


### model 1
fit_coxAt1 <-
  tbl_data_survival %>%
  filter( TAU_binary == "Tau+" & ABETA_binary == "Ab+" ) %>% 
  coxph( formula = Surv( time = Month_bl ,
                         event = event ,
                         type = "right" ) ~ Hippocampus_bl_binary * CORTISOL_bl_binary)

# summary of results
fit_coxAt1 %>% summary()


### model 2
fit_coxAt2 <-
  tbl_data_survival %>%
  filter( TAU_binary == "Tau+" & ABETA_binary == "Ab+" ) %>% 
  coxph( formula = Surv( time = Month_bl ,
                         event = event ,
                         type = "right" ) ~ Hippocampus_bl_binary * CORTISOL_bl_binary + AGE + PTGENDER + SYS_bl  + APOE4)


# summary of results
fit_coxAt2 %>% summary()


# summary model comparison

stargazer::stargazer(fit_coxAt1, fit_coxAt2,
                     no.space=FALSE,
                     # omit.stat=c("LL" , "ser","f"), 
                     ci=TRUE, ci.level=0.95, ci.separator = " | ",
                     align = TRUE,
                     digits = 2,
                     font.size = "large",
                     single.row = FALSE,
                     keep.stat = c("n","rsq", "ll"),
                     # order=c(1,2,7,3,4,5,6),
                     column.labels=c("cox model 1", "cox model 2"),
                     model.names = FALSE,
                     model.numbers = FALSE,
                     dep.var.caption="months until progression to dementia",
                     dep.var.labels="",
                     covariate.labels=c("Hippocampus (small)",
                                        "Cortisol (high)",
                                        "Hippocampus (small) * Cortisol (high)", 
                                        "Age", 
                                        "Sex (female)",
                                        "Systolic bp",
                                        "APOE4 status (E4+)"),
                     type = 'html', out = "20221024_cox-models_AbetaTau-positive.html")








#####################################################################################################################
######################################## Kaplan–Meier estimator #####################################################
#####################################################################################################################



###### model 1: influence of hippocampal volume on progression MCI -> AD

# fit model
fit_Hippocampus <-
  tbl_data_survival %>% 
  survfit( formula = Surv( time = Month_bl , 
                           event = event ,
                           type = "right" ) ~ Hippocampus_bl_binary ,
           conf.int = CI_level ,
           conf.type = "plain" )

# plot model
plot_fit_Hippocampus <-
  ggsurvplot( data = tbl_data_survival ,
              fit = fit_Hippocampus ,
              pval = FALSE , 
              conf.int = TRUE ,
              conf.int.alpha = 0.1 ,
              surv.median.line = "hv" ,
              palette = c( "#83c756", "#7d1196" ) ,
              xlim = c( 0 , 102 ) ,
              ylim = c( 0 , 1.02 ) ,
              axes.offset = FALSE ,
              font.legend = c( 20 , "black" ) ,
              font.tickslab = c( 20 , "black" ) ,
              font.x = c( 20 , "black" ) ,
              font.y = c( 20 , "black" ) ,
              legend.position = "top" ,
              #         legend = c( 0.75 , 0.85 ) ,
              legend.title = "" ,
              legend.labs = c( "HV small", "HV large" )) +
  labs( x = "Time (months)" , y = "Estimated survival probability" ) 


plot_fit_Hippocampus 



#### Log rank test:

# test statistic:
tbl_data_survival %>% 
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ Hippocampus_bl_binary ) %>% 
  .$chisq

# p-value:
tbl_data_survival %>% 
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ Hippocampus_bl_binary ) %>% 
  {1 - pchisq( q = .$chisq , df = length( x = .$n ) - 1 )}



###### model 2: influence of cortisol on progression MCI -> AD

# fit model
fit_Cortisol <-
  tbl_data_survival %>% 
  survfit( data = . ,
           formula = Surv( time = Month_bl , 
                           event = event ,
                           type = "right" ) ~ CORTISOL_bl_binary ,
           conf.int = CI_level ,
           conf.type = "plain" )


# plot model
plot_fit_Cortisol <-
  ggsurvplot( data = tbl_data_survival ,
              fit = fit_Cortisol ,
              pval = FALSE , 
              conf.int = TRUE ,
              conf.int.alpha = 0.1 ,
              surv.median.line = "hv" ,
              palette = c( "#f58f01" , "#77a7bb" ) ,
              xlim = c( 0 , 102 ) ,
              ylim = c( 0 , 1.02 ) ,
              axes.offset = FALSE ,
              font.legend = c( 20 , "black" ) ,
              font.tickslab = c( 20 , "black" ) ,
              font.x = c( 20 , "black" ) ,
              font.y = c( 20 , "black" ) ,
              legend.position = "top" ,
              #           legend = c( 0.75 , 0.85 ) ,
              legend.title = "" ,
              legend.labs = c( "Cortisol high", "Cortisol low" ) ) +
  labs( x = "Time (months)" , y = "Estimated survival probability" ) 


plot_fit_Cortisol 


#### Log rank test:

# test statistic:
tbl_data_survival %>% 
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CORTISOL_bl_binary ) %>% 
  .$chisq

# p-value:
tbl_data_survival %>% 
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CORTISOL_bl_binary ) %>% 
  {1 - pchisq( q = .$chisq , df = length( x = .$n ) - 1 )}




###### model 3: influence of the interaction of hippocampal volume and cortisol on progressio MCI -> AD

# fit model
fit_Hippocampus_Cortisol <-
  tbl_data_survival %>% 
  survfit( data = . ,
           formula = Surv( time = Month_bl , 
                           event = event ,
                           type = "right" ) ~ CortByHip ,
           conf.int = CI_level ,
           conf.type = "plain" )



# plot model
plot_fit_Hippocampus_Cortisol <-
  ggsurvplot( data = tbl_data_survival ,
              fit = fit_Hippocampus_Cortisol ,
              pval = FALSE ,
              conf.int = TRUE ,
              conf.int.alpha = 0.1 ,
              surv.median.line = "hv" ,
              palette = c( "#83c756", "#7d1196" , "#f58f01" , "#77a7bb" ) ,
              xlim = c( 0 , 102 ) ,
              ylim = c( 0 , 1.02 ) ,
              axes.offset = FALSE ,
              font.legend = c( 20 ,  "black" ) ,
              font.tickslab = c( 20 ,  "black" ) ,
              font.x = c( 20 ,  "black" ) ,
              font.y = c( 20 , "black" ) ,
              legend.position = "top" ,
              #    legend = c( 0.75 , 0.9 ) ,
              legend.title = "" ,
              legend.labs = c( "HV large / Cortisol low" , "HV large / Cortisol high", "HV small / Cortisol high", "HV small / Cortisol low" ) ) +
  guides(color=guide_legend(ncol=2)) +
  labs( x = "Time (months)" , y = "Estimated survival probability" ) 



plot_fit_Hippocampus_Cortisol 




#### Log rank tests with bonferroni correction:

# number of comparisons
number_comparisons = 3



### comparison: "HV=large & Cort=low"  <-> CortByHip == "HV=large & Cort=high"

# test statistic:
tbl_data_survival %>% 
  filter( CortByHip == "HV=large & Cort=low" | CortByHip == "HV=large & Cort=high" ) %>%  
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CortByHip ) %>% 
  .$chisq

# p-value:
tbl_data_survival %>% 
  filter( CortByHip == "HV=large & Cort=low" | CortByHip == "HV=large & Cort=high" ) %>%
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CortByHip ) %>% 
  {1 - pchisq( q = .$chisq , df = length( x = .$n ) - 1 )} * number_comparisons


### comparison: "HV=large & Cort=low"  <-> CortByHip == "HV=small & Cort=high"

# test statistic:
tbl_data_survival %>% 
  filter( CortByHip == "HV=large & Cort=low" | CortByHip == "HV=small & Cort=high" ) %>%  
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CortByHip ) %>% 
  .$chisq

# p-value:
tbl_data_survival %>% 
  filter( CortByHip == "HV=large & Cort=low" | CortByHip == "HV=small & Cort=high" ) %>%
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CortByHip ) %>% 
  {1 - pchisq( q = .$chisq , df = length( x = .$n ) - 1 )} * number_comparisons


### comparison: "HV=large & Cort=low"  <-> CortByHip == "HV=small & Cort=low"

# test statistic:
tbl_data_survival %>% 
  filter( CortByHip == "HV=large & Cort=low" | CortByHip == "HV=small & Cort=low" ) %>%  
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CortByHip ) %>% 
  .$chisq

# p-value:
tbl_data_survival %>% 
  filter( CortByHip == "HV=large & Cort=low" | CortByHip == "HV=small & Cort=low" ) %>%
  survdiff( formula = Surv( time = Month_bl , event = event , type = "right" ) ~ CortByHip ) %>% 
  {1 - pchisq( q = .$chisq , df = length( x = .$n ) - 1 )} * number_comparisons





###### arrange all plots and save

# create empty placeholder plot
placeholder <- ggplot() + theme_void()




# arrange plots
figure <- ggarrange( plotlist = list( plot_fit_Hippocampus$plot , plot_fit_Cortisol$plot, plot_fit_Hippocampus_Cortisol$plot , placeholder ) ,
                     labels = c( "A", "B" , "C" , "D") ,
                     nrow = 2 ,
                     ncol = 2 ,
                     font.label = list( size = 25 ) )


# save plot as png-file
figure %>% 
  ggsave( plot = . ,
          filename = paste0( Sys.Date() , "_figure3_V10" , ".svg" ) ,
          device = "svg" ,
          path = "~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/02_plots/03_survival_analysis-KapplanMeierEstimator" ,
          width = 1124 , 
          height = 770 , 
          units = "px" ,
          dpi = 72 )





