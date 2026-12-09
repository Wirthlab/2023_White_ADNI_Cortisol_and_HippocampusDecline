#################################################################################################################
######################### script: BASELINE DESCRIPTION FOR CORTFUNC PROJECT (ADNI STUDY) ########################
################################################# content #######################################################

### creation of sample description of continues variables 
#     - for total sample and sample split in cortisol groups 
#     - calculate two- sample t-test, incl. p-value
#     * create table: tbl_cont
#
### creation of sample description of categorical variables 
#     - for total sample and sample split in cortisol groups 
#     - calculate chi-squared test, incl. p-value
#     * create table: tbl_cat
#
### join all into one concise baseline description table, adjust names and orders of variables and save
#
### post-hoc lin. regression to check for differences in hippovolume between cortisol groups when correcting for co-variates

### script author: René Mauer, Silke White
#####################################################################################################################



#####################################################################################################################
######################################## R packages and data import #################################################
#####################################################################################################################


# load R packages
library( package = "dplyr" )
library( package = "tidyr" )
library( package = "writexl" )
library("lm.beta")


# set working directory
setwd( "~/Documents/10_Wirthlab/02_CORTFUNC/02_data" )

# pull data
tbl_data <- readRDS( file = "2022-10-22_data_CORTFUNC_sample.rds" )



#####################################################################################################################
##################################### baseline description table ####################################################
#####################################################################################################################

# only baseline is needed for description
tbl_data <- tbl_data %>% filter( VISCODE == "bl" )




#####################################################################################################################
################## table tbl_cont: sample description of continuous variables  ######################################
#####################################################################################################################


# convert data from wide to long format
# include selection of needed variables
tbl_cont_long <- 
  tbl_data %>%
  select( "CORTISOL_bl_binary" , "CORTISOL_bl" , "AGE" , "BMI_bl" , "PTEDUCAT" , "DIA_bl" , "SYS_bl" ,
          "ABETA" , "TAU" , "Hippocampus_bl_normICV" , "ADAS13" , "CDRSB" , "MMSE" , "GDTOTAL" ) %>% 
  pivot_longer( cols = !"CORTISOL_bl_binary" ,
                names_to = "variable" ,
                values_to = "value" ,
                values_drop_na = TRUE )




############### total sample


# calculate mean and standard deviation per variable, merge both into one cell and select needed columns 
tbl_cont_total = tbl_cont_long %>% 
  group_by( variable ) %>% 
  summarise( "mean" = round( x = mean( x = value ) , digits = 1 ) ,
             "sd" = round( x = sd( x = value ) , digits = 1 ) )  %>% 
  mutate( "total_sample" := paste0( mean , " \u00B1 " , sd ) ) %>% 
  select( variable , total_sample )




############### per group

# calculate mean and standard deviation per variable and group and merge both into one cell
tbl_cont_group <- 
  tbl_cont_long %>% 
  group_by( variable , CORTISOL_bl_binary ) %>% 
  summarise( "mean" = round( x = mean( x = value ) , digits = 1 ) ,
             "sd" = round( x = sd( x = value ) , digits = 1 ) ) %>% 
  mutate( "result_group" := paste0( mean , " \u00B1 " , sd ) )

# convert data from long to wide format
tbl_cont_group <- 
  tbl_cont_group %>%
  pivot_wider( id_cols = variable ,
               names_from = CORTISOL_bl_binary ,
               values_from = result_group )



############### t-test

# apply two sample t-test for each variable to get statistics and p-values
tbl_cont_test <- 
  tbl_cont_long %>% 
  group_by( variable ) %>%
  summarise( "test_statistic" = round( x = t.test( formula = value ~ CORTISOL_bl_binary , alternative = "two.sided" , paired = FALSE )[[ "statistic" ]] , digits = 3 ) ,
             "p_value" = round( x = t.test( formula = value ~ CORTISOL_bl_binary , alternative = "two.sided" , paired = FALSE )[[ "p.value" ]] , digits = 3 ) )




############### join data sets


# merge results of total sample, subgroups and p-values together
tbl_cont <- 
  tbl_cont_total %>% 
  left_join( x = . , y = tbl_cont_group , by = "variable" ) %>%
  left_join( x = . , y = tbl_cont_test , by = "variable" ) 




#####################################################################################################################
###################### table tbl_cat: sample description of categorical variables ###################################
#####################################################################################################################


# convert data from wide to long format
# include selection of needed variables
tbl_cat_long <- 
  tbl_data %>%
  select( "CORTISOL_bl_binary" , "PTGENDER" , "APOE4" , "ABETA_binary" , "TAU_binary" ) %>% 
  pivot_longer( cols = !"CORTISOL_bl_binary" ,
                names_to = "variable" ,
                values_to = "value" ,
                values_drop_na = TRUE )




############### total sample


# calculate frequency and proportion pro variable, merge both into one cell and select needed columns 
tbl_cat_total <- 
  tbl_cat_long %>%
  group_by( variable , value ) %>%
  summarise( "frequency" = n() ) %>% 
  mutate( "relative_frequency" = round( x = ( frequency / sum( x = frequency ) ) * 100 , digits = 1 ) ,
          "total_sample" := paste0( frequency , " (" , relative_frequency , "%)" ) ) %>% 
  select( variable , value , total_sample )





############### per group


# calculate frequency and proportion pro variable and subgroup and merge both into one cell
tbl_cat_group <- 
  tbl_cat_long %>%
  group_by( variable , value , CORTISOL_bl_binary ) %>%
  summarise( "frequency" = n() ) %>% 
  group_by( variable , CORTISOL_bl_binary ) %>%
  mutate( "relative_frequency" = round( x = ( frequency / sum( x = frequency ) ) * 100 , digits = 1 ) ,
          "result_group" := paste0( frequency , " (" , relative_frequency , "%)" ) )

# convert data from long to wide format
tbl_cat_group <- 
  tbl_cat_group %>%
  pivot_wider( id_cols = c( variable , value ) ,
               names_from = CORTISOL_bl_binary ,
               values_from = result_group )




############### chi-squared test

# apply chi-squared test for each variable to get statistics and p-values
tbl_cat_test <- 
  tbl_cat_long %>% 
  group_by( variable ) %>%
  summarise( "test_statistic" = round( x = chisq.test( x = CORTISOL_bl_binary , y = value )[[ "statistic" ]] , digits = 3 ) ,
             "p_value" = round( x = chisq.test( x = CORTISOL_bl_binary , y = value )[[ "p.value" ]] , digits = 3 ) )




############### join data sets


# merge results of total sample, subgroups and p-values together and filter data
tbl_cat <- 
  tbl_cat_total %>% 
  left_join( x = . , y = tbl_cat_group , by = c( "variable" , "value" ) ) %>% 
  left_join( x = . , y = tbl_cat_test , by = "variable" ) %>% 
  filter( value %in% c( "Ab+" , "E4+" , "Female" , "Tau+" ) )  




#####################################################################################################################
################################### table tbl: merge separate tables into one #######################################
#####################################################################################################################


# create column "value" for table tbl_cont and merge both tables
tbl <- 
  tbl_cont %>% 
  mutate( "value" = NA , .after = variable ) %>% 
  bind_rows( . , tbl_cat )

# adjust names and order of variables  
tbl <- 
  tbl %>% 
  mutate( "order" = case_when( variable == "AGE" ~ 1 ,
                               variable == "PTEDUCAT" ~ 2 ,
                               variable == "PTGENDER" ~ 3 ,
                               variable == "ADAS13" ~ 4 ,
                               variable == "CDRSB" ~ 5 ,
                               variable == "GDTOTAL" ~ 6 ,
                               variable == "MMSE" ~ 7 ,
                               variable == "APOE4" ~ 8 ,
                               variable == "CORTISOL_bl" ~ 9 ,
                               variable == "ABETA" ~ 10 ,
                               variable == "ABETA_binary" ~ 11 ,
                               variable == "TAU" ~ 12 ,
                               variable == "TAU_binary" ~ 13 ,
                               variable == "Hippocampus_bl_normICV" ~ 14 ,
                               variable == "BMI_bl" ~ 15 ,
                               variable == "SYS_bl" ~ 16 ,
                               variable == "DIA_bl" ~ 17 ) ,
          
          "variable" = case_when( variable == "AGE" ~ "Age (years)" ,
                                  variable == "PTEDUCAT" ~ "Education (years)" ,
                                  variable == "PTGENDER" ~ "Gender: females n (%)" ,
                                  variable == "ADAS13" ~ "ADAS13" ,
                                  variable == "CDRSB" ~ "CDR-SB" ,
                                  variable == "GDTOTAL" ~ "GDS" ,
                                  variable == "MMSE" ~ "MMSE" ,
                                  variable == "APOE4" ~ "ApoE status: e4+ n (%)" ,
                                  variable == "CORTISOL_bl" ~ "Plasma cortisol (ng/ml)" ,
                                  variable == "ABETA" ~ "Aβ1-42 (pg/ml)" ,
                                  variable == "ABETA_binary" ~ "Aβ+: n (%)" ,
                                  variable == "TAU" ~ "t-tau (pg/ml)" ,
                                  variable == "TAU_binary" ~ "t-tau+: n (%)" ,
                                  variable == "Hippocampus_bl_normICV" ~ "Hippocampal volume (mm3), normalized" ,
                                  variable == "BMI_bl" ~ "BMI (kg/m2)" ,
                                  variable == "SYS_bl" ~ "Systolic PB (mmHg)" ,
                                  variable == "DIA_bl" ~ "Diastolic PB (mmHg)" ) ) %>% 
  arrange( order ) %>% 
  select( !order )





#####################################################################################################################
#################################### save table tbl as excel file ###################################################
#####################################################################################################################




# save table tbl as excel file
write_xlsx( x = tbl ,
            path = paste0( "~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/03_result_tables/01_bl_sample_description/" , 
                           Sys.Date() , ".xlsx" ) )




#####################################################################################################################
### linear regression to check for differences in hippo volume at baseline between cort groups
#####################################################################################################################

# model 1 unadjusted
linreg1 <- lm(Hippocampus_bl_normICV ~ CORTISOL_bl_binary, data = tbl_data, na.action = na.omit)
summary(linreg1)
lm.beta(linreg1)


# model 2 adjusted
linreg2 <- lm(Hippocampus_bl_normICV ~ CORTISOL_bl_binary + AGE + PTGENDER + SYS_bl + APOE4, data = tbl_data, na.action = na.omit)
summary(linreg2)
lm.beta(linreg2)


