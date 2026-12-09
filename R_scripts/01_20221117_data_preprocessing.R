###############################################################################################################
######################## script: DATA PRE-PROCESSING FOR CORTFUNC PROJECT (ADNI STUDY) ########################
################################################# content #####################################################

### data collection, formatting, and merging into one table
#   * data directly accessed through ADNI R package: 
#                       - adnimerge-dataset: demographics, hippo + icv, Apoe4, clinicals
#                       - rbmraw-dataset: cortisol 
#                       - gdscale-dataset: depression
#                       - vitals-dataset: blood pressure, height, weight
#   * datatables downloaded via adni website and imported here: 
#                       - MRI-data: fusiform, entorhinal, middle temporal, lateral and medial orbitofrontal 
#                       - CSF-data: Abeta, ttau, ptau 
#                       - Cognition-data: composite scores for memory and executive function
# 
### filtering of data according to project selection flowchart
#   - MCI @ bl AND MCI or AD @ follow up visits
#   - cortisol @ bl
#   - observations until 100 months post-bl
#   - hippocampus measures available
#
### creation of new variables that are needed for analysis
#   - normalized hippocampus and other brain region volumes (to ICV)
#   - relative change in hippocamous volume
#   - median split for cortisol (low/high) and hippocampus volume (large/small)
#   - Abeta /tau split into positive and negative (threshold values literature based)
#   - cortisol-hippocampus risk groups (hvlarge/cortlow, hvlarge/corthigh, hvsmall/cortlow, hvsmall/corthigh)
#   - define disease progression MCI -> AD (1=yes; 0=no)
#
# saving study sample dataset

### script author: René Mauer, Silke White
#####################################################################################################################


#####################################################################################################################
######################################## R packages and working directory ###########################################
#####################################################################################################################

### install R packages
# to install R package "ADNIMERGE" please visit "https://adni.bitbucket.io/" for more information and download the compressed source file "ADNIMERGE_0.0.1.tar" from ...????

### load R packages
library( package = "ADNIMERGE" )
library( package = "dplyr" )
library( package = "writexl" )





#####################################################################################################################
################################# data collection and formatting #####################################################
#####################################################################################################################


######################################## ADNI data #################################################################

### Note:
# CSF data are not collected through this table, since they appear to be flawed

### Note:
# there are three columns for months since baseline ... which differ slightly
# we use "Month.bl", as this seems to be the correct one


# import data and select needed columns 
tbl_adni <- 
  adnimerge %>% 
  as_tibble() %>% 
  select( "RID" , "SITE" , "EXAMDATE" , "VISCODE" , "Month.bl" , 
          "PTGENDER" , "PTEDUCAT" , "AGE" , "DX.bl" , "DX" ,
          "Hippocampus.bl" , "Hippocampus" , "ICV.bl" , "ICV" ,
          "APOE4" , "CDRSB" , "ADAS13" , "MMSE" , "FAQ" )

# remove additional column labels (all except "EXAMDATE") and adjust date format, rename columns
tbl_adni <- 
  tbl_adni %>% 
  mutate( across( .cols = !"EXAMDATE" , .fns = as.vector ) ) %>% 
  mutate( "EXAMDATE" = as.Date( x = as.character( x = EXAMDATE ) ) ) %>% 
  rename( "Month_bl" = "Month.bl" , "DX_bl" = "DX.bl" , "Hippocampus_bl" = "Hippocampus.bl" , "ICV_bl" = "ICV.bl" )




######################################## Cortisol data #############################################################


### Note:
# only read out baseline data

# import data, select baseline rows and needed columns, rename columns
tbl_cort <- 
  rbmraw %>% 
  as_tibble() %>%
  filter( VISCODE == " baseline" & ANALYTE == "Cortisol (Cortisol) (ng/ml)" ) %>% 
  select( "RID" , "AVALUE" ) %>% 
  rename( "CORTISOL_bl" = "AVALUE" )

# remove additional column labels (all except "CORTISOL.bl") and adjust column format
tbl_cort <- 
  tbl_cort %>% 
  mutate( across( .cols = !"CORTISOL_bl" , .fns = as.vector ) ) %>% 
  mutate( "CORTISOL_bl" = as.numeric( x = CORTISOL_bl ) )




############################################ MRI data ################################################################

setwd('~/Nextcloud/10_Wirthlab/02_CORTFUNC/02_data/02_tables_used_FREEZE')

# download data directly from loni.adni webpage, then import here
tbl_mri <- read.csv( file = "20220215_UCSFFSX_11_02_15.csv" )


# mistake in data:
# the participants 40 and 994 have two "bl" ("sc") rows
# -> remove the first row for participants 40 and the last row for participants 994 according to the other time points
tbl_mri <- tbl_mri %>% filter( !( ( RID == 40 & EXAMDATE == "2005-10-24" ) | ( RID == 994 & EXAMDATE == "2011-12-06" ) ) )


# description of important columns:
# ST88SV … Volume (WM Parcellation) of RightHippocampus 
# ST24CV … Volume (Cortical Parcellation) of LeftEntorhinal 
# ST83CV … Volume (Cortical Parcellation) of RightEntorhinal 
# ST26CV … Volume (Cortical Parcellation) of LeftFusiform 
# ST85CV … Volume (Cortical Parcellation) of RightFusiform 
# ST40CV … Volume (Cortical Parcellation) of LeftMiddleTemporal 
# ST99CV … Volume (Cortical Parcellation) of RightMiddleTemporal 
# ST36CV … Volume (Cortical Parcellation) of Left lateral orbitofrontal 
# ST95CV … Volume (Cortical Parcellation) of Right lateral orbitofrontal 
# ST39CV … Volume (Cortical Parcellation) of Left medial orbitofrontal 
# ST98CV … Volume (Cortical Parcellation) of Right medial orbitofrontal 


# calculate Volume sum of left and right of each region
tbl_mri <- 
  tbl_mri %>% 
  mutate( "Entorhinal" = ST24CV + ST83CV ,
          "Fusiform" = ST26CV + ST85CV ,
          "MidTemp" = ST40CV + ST99CV ,
          "LatOrbitoFrontal" = ST36CV + ST95CV ,
          "MedOrbitoFrontal" = ST39CV + ST98CV )

# remove bl rows, because only 17 participants have freeSurver bl data ...but all of them have sc data
# sc data will then be used as bl
tbl_mri <- tbl_mri %>% filter( VISCODE != "bl" ) %>% mutate( "VISCODE" = recode( .x = VISCODE , "sc" = "bl" ) )

# save baseline values in variables
tbl_mri <- tbl_mri %>% group_by( RID ) %>% mutate( "Entorhinal_bl" = Entorhinal[1] ,
                                                   "Fusiform_bl" = Fusiform[1] ,
                                                   "MidTemp_bl" = MidTemp[1] ,
                                                   "LatOrbitoFrontal_bl" = LatOrbitoFrontal[1] ,
                                                   "MedOrbitoFrontal_bl" = MedOrbitoFrontal[1] )

# select columns
tbl_mri <- tbl_mri %>% select( "RID" , "VISCODE" , 
                               "Entorhinal" , "Fusiform" , "MidTemp" , "LatOrbitoFrontal" , "MedOrbitoFrontal" , 
                               "Entorhinal_bl" , "Fusiform_bl" , "MidTemp_bl" , "LatOrbitoFrontal_bl" , "MedOrbitoFrontal_bl" )




######################################## CSF Biomarker data ##########################################################

### Note:
# the values for "ABETA" , "TAU" , "PTAU" seem to be faulty in "adnimerge" dataset
# ... so we take the values from the via loni.adni webpage downloaded Biomarker table

# the values for "ABETA" , "TAU" , "PTAU" will be taken from rows "MEDIAN" in BATCH column

# only baseline values taken


# import data
tbl_csf <- read.csv( file = "20211028_UPENNBIOMK_MASTER.csv" )

# select rows and columns
tbl_csf <- 
  tbl_csf %>% 
  as_tibble() %>%
  filter( BATCH == "MEDIAN" & VISCODE == "bl" ) %>% 
  select( "RID" , "ABETA" , "TAU" , "PTAU" )




######################################## Depression data ##########################################################

### Note
# only baseline values taken

# import data, select baseline rows and needed columns, remove additional column labels
tbl_gdscale <- 
  gdscale %>% 
  as_tibble() %>%
  filter( VISCODE == "sc" ) %>% 
  select( "RID" , "GDTOTAL" ) %>%  
  mutate( across( .fns = as.vector ) )




##################################### blood pressure, height, weight (BMI data) ###############################################

### Note
# only baseline values taken


# import data, select baseline rows and rename variables
tbl_vitals <- 
  vitals %>% 
  as_tibble() %>%
  filter( VISCODE == "sc" ) %>% 
  mutate( "VISCODE" = "bl" ) %>% 
  rename( "DIA_bl" = "VSBPDIA" , "SYS_bl" = "VSBPSYS" )


# calculate BMI and round them to one decimal place
### Note "weight":
# some of the weight measurements are in kg, some in pounds
# calculate kg for all of them.
# one british pound equals 0.45359237 kg
### Note "height":
# some of the height measurements are in m, some in inch
# calculate m for all of them.
# one  Inch equals 2.54 cm or 0.0254 m.
tbl_vitals <- 
  tbl_vitals %>% 
  mutate( "weight_kg" = if_else( condition = ( VSWTUNIT == "pounds" ) , 
                                 true = VSWEIGHT * 0.45359237 , 
                                 false = VSWEIGHT ) ,
          "height_m" = if_else( condition = ( VSHTUNIT == "inches" ) , 
                                true = VSHEIGHT * 0.0254 , 
                                false = VSHEIGHT / 100 ) ,
          "BMI_bl" := round( x = weight_kg / height_m^2 , digits = 1 ) ) 
          
          
# select needed columns, remove all additional column labels (all except "USERDATE") and adjust date format
tbl_vitals <- 
  tbl_vitals %>%
  select( "RID" , "SITEID" , "USERDATE" , "DIA_bl" , "SYS_bl" , "BMI_bl" ) %>%  
  mutate( across( .cols = !"USERDATE" , .fns = as.vector ) ) %>% 
  mutate( "USERDATE" = as.Date( x = as.character( x = USERDATE ) ) )



######################################## Data cognition composites ##########################################################


# download data directly from loni.adni webpage, then import here
tbl_mem <- read.csv( file = "UWNPSYCHSUM_12_13_21.csv" )

# select needed columns
tbl_mem <- 
  tbl_mem %>%
  select( "RID" , "VISCODE" , "ADNI_MEM" , "ADNI_EF" )




#####################################################################################################################
############################################ join data sets #########################################################
#####################################################################################################################

### Note:
# to the dataset "tbl_adni" all other datasets are being attached via "left join"

### Note:
# cortisol, csf and depression data will only be matched through column "RID", to not create empty rows for other timepoints
# vital, cognition and MRI data will be matched through columns "RID" and "VISCODE"


# add data "tbl_adni" in the followng order:
# add cortisol data
# add CSF Biomarker data
# add depression data
# add vital data
# add cognition composite data
# add MRI data
tbl <- 
  tbl_adni %>% 
  left_join( x = . , y = tbl_cort , by = "RID" ) %>%  
  left_join( x = . , y = tbl_csf , by = "RID" ) %>% 
  left_join( x = . , y = tbl_gdscale , by = "RID" ) %>% 
  left_join( x = . , y = tbl_vitals , by = "RID" ) %>% 
  left_join( x = . , y = tbl_mri , by = c( "RID" , "VISCODE" ) ) %>% 
  left_join( x = . , y = tbl_mem , by = c( "RID" , "VISCODE" ) )
  





######################### count participants ########################################################################
tbl %>% filter( VISCODE == "bl" ) %>% group_by( DX_bl ) %>% count() 
# AD 402, CN 527, EMCI 406, LMCI 661, SMC 306, NA 18 
#####################################################################################################################





#####################################################################################################################
##################################### filter dataset ################################################################
#####################################################################################################################


# keep participants with MCI at baseline AND MCI or AD at any of the following timeframes
# participants with only one row need to be removed, as they show only baseline
# ... with no information about the progression
# this also deletes rows not containing a diagnosis
tbl <- 
  tbl %>%
  filter( DX_bl %in% c( "EMCI" , "LMCI" , "SMC" ) & DX %in% c( "MCI" , "Dementia" ) ) %>% 
  add_count( RID , name = "num_rows" ) %>%
  filter( num_rows > 1 ) %>%
  select( !"num_rows" )



######################### count participants ########################################################################
tbl %>% filter( VISCODE == "bl" ) %>% group_by( DX_bl ) %>% count()
# EMCI 336, LMCI 599
#####################################################################################################################


### Cortisol baseline values must be present
# remove all rows without baseline cortisol
tbl <- 
  tbl %>%
  filter( !is.na( x = CORTISOL_bl ) ) 


######################### count participants ########################################################################
tbl %>% filter( VISCODE == "bl" ) %>% group_by( DX_bl ) %>% count()
# MCI 378
#####################################################################################################################


## only longitudinal assessments up to 100 months needed
# only keep observsations up to 100months
tbl <- 
  tbl %>%
  filter( Month_bl <= 100 ) 


## Hippocampus baseline values must be present
# remove all rows without baseline hippocampus values
# remove all missing values of hippocampus 
tbl <- 
  tbl %>%
  filter( !is.na( x = Hippocampus_bl ) & !is.na( x = Hippocampus ) ) 



######################### count participants ########################################################################
tbl %>% filter( VISCODE == "bl" ) %>% group_by( DX_bl ) %>% count()
# MCI 304
#####################################################################################################################





#####################################################################################################################
################################### creation of new variables #######################################################
#####################################################################################################################


###### continuous variables


# calculate threshold to define several variables
ICV_bl_mean <- tbl %>% filter( VISCODE == "bl" ) %>% pull( var = "ICV_bl" ) %>% mean()


# create new variables
tbl <-
  tbl %>%
  mutate( "Hippocampus_bl_normICV" = ( Hippocampus_bl / ICV_bl ) * ICV_bl_mean , ### normalize baseline hippocampal volume to baseline ICV

          ### relative change of hippocampal volume compared to baseline hippocampal volume
          "Hippocampus_rel_change" = ( Hippocampus - Hippocampus_bl ) / Hippocampus_bl * 100 ,
          
          
          
          ### normalize entorhinal volume to baseline ICV
          "Entorhinal_bl_normICV" = ( Entorhinal_bl / ICV_bl ) * ICV_bl_mean ,

          ### relative change of entorhinal volume compared to baseline entorhinal volume
          "Entorhinal_rel_change" = ( Entorhinal - Entorhinal_bl ) / Entorhinal_bl * 100 ,



          ### normalize fusiform volume to baseline ICV
          "Fusiform_bl_normICV" = ( Fusiform_bl / ICV_bl ) * ICV_bl_mean ,

          ### relative change of fusiform volume compared to baseline fusiform volume
          "Fusiform_rel_change" = ( Fusiform - Fusiform_bl ) / Fusiform_bl * 100 ,



          ### normalize middel temporal volume to baseline ICV
          "MidTemp_bl_normICV" = ( MidTemp_bl / ICV_bl ) * ICV_bl_mean ,

          ### relative change of middel temporal volume compared to baseline middel temporal volume
          "MidTemp_rel_change" = ( MidTemp - MidTemp_bl ) / MidTemp_bl * 100 ,



          ### normalize lateral orbitofrontal volume to baseline ICV
          "LatOrbitoFrontal_bl_normICV" = ( LatOrbitoFrontal_bl / ICV_bl ) * ICV_bl_mean ,

          ### relative change of lateral orbitofrontal volume compared to baseline lateral orbitofrontal volume
          "LatOrbitoFrontal_rel_change" = ( LatOrbitoFrontal - LatOrbitoFrontal_bl ) / LatOrbitoFrontal_bl * 100 ,



          ### normalize medial orbitofrontal volume to baseline ICV
          "MedOrbitoFrontal_bl_normICV" = ( MedOrbitoFrontal_bl / ICV_bl ) * ICV_bl_mean ,

          ### relative change of medial orbitofrontal volume compared to baseline medial orbitofrontal volume
          "MedOrbitoFrontal_rel_change" = ( MedOrbitoFrontal - MedOrbitoFrontal_bl ) / MedOrbitoFrontal_bl * 100 )




###### categorical variables


# calculate threshold to define several variables
CORTISOL_bl_median <- tbl %>% filter( VISCODE == "bl" ) %>% pull( var = "CORTISOL_bl" ) %>% median()
Hippocampus_bl_normICV_median <- tbl %>% filter( VISCODE == "bl" ) %>% pull( var = "Hippocampus_bl_normICV" ) %>% median()


# create new variables
tbl <-
  tbl %>%
  mutate( "PTGENDER" = factor( x = PTGENDER , levels = c( "Female" , "Male" ) , labels = c( "Female" , "Male" ) ) ,
          
          ### split APOE4 into APOE4 positive and negative group
          "APOE4" = if_else( condition = ( APOE4 == 0 ) , true = "E4-" , false = "E4+" ) , 
          
          ### split ABETA into a Abeta positive (<192 pg/ml) and a Abeta negative (>= 192 pg/ml)
          "ABETA_binary" = if_else( condition = ( ABETA <= 192 ) , true = "Ab+" , false = "Ab-" ) ,
          
          ### split t-tau into a t-tau positive (>=93 pg/ml) and t-tau negative (< 93 pg/ml)
          "TAU_binary" = if_else( condition = ( TAU >= 93 ) , true = "Tau+" , false = "Tau-" ) ,
          
          ### median-split cortisol values into "low" and "high" cortisol group
          "CORTISOL_bl_binary" = factor( x = if_else( condition = CORTISOL_bl >= CORTISOL_bl_median ,
                                                      true = "high" , false = "low" ) ,
                                         levels = c( "low" , "high" ) ,
                                         labels = c( "low" , "high" ) ,
                                         ordered = TRUE ) ,
          
          ### median-split hippocampal volume into "small" and "large" 
          "Hippocampus_bl_binary" = factor( x = if_else( condition = ( Hippocampus_bl_normICV >= Hippocampus_bl_normICV_median ) , 
                                                         true = "large" , false = "small" ) ,
                                            levels = c( "small" , "large" ) ,
                                            labels = c( "small" , "large" ) ,
                                            ordered = TRUE ) ,
          
          ### create a new variable containing all combination groups of 
          ## ..."Hippocampus_bl_binary" and "CORTISOL_bl_binary" 
          "CortByHip" = factor( x = paste( Hippocampus_bl_binary , CORTISOL_bl_binary , sep = "_" ) ,
                                levels = c( "large_low" , "large_high" , "small_high" , "small_low" ) ,
                                labels = c( "HV=large & Cort=low" , "HV=large & Cort=high" , "HV=small & Cort=high" , "HV=small & Cort=low" ) ) ,
          
          ### define event of disease progression (progression from MCI to AD) for later Cox Analysis
          # 0: MCI
          # 1: AD (target event)
          "event" = if_else( condition = ( DX == "Dementia" ) , true = 1 , false = 0 ) )





########################################################################################################
################################### save data set ######################################################
########################################################################################################


# as excel file
tbl %>%
  write_xlsx( x = . , path = paste0( "~/Documents/10_Wirthlab/02_CORTFUNC/02_data/" , Sys.Date() , "_data_CORTFUNC_sample.xlsx" ) )

# as csv file
tbl %>%
  write.csv( x = . , file = paste0( "~/Documents/10_Wirthlab/02_CORTFUNC/02_data/" , Sys.Date() , "_data_CORTFUNC_sample.csv" ) )

# as rds file
tbl %>%
  saveRDS( object = . , file = paste0( "~/Documents/10_Wirthlab/02_CORTFUNC/02_data/" , Sys.Date() , "_data_CORTFUNC_sample.rds" ) )



