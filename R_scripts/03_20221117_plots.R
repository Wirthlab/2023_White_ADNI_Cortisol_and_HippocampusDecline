#################################################################################################################
########################## script: RELATIONSHIP PLOTS FOR CORTFUNC PROJECT (ADNI STUDY) #########################
################################################# content #######################################################


### creation of violin plot including boxplot individual datapoints: 
#             hippocampal volume between cortisol groups at baseline

### creation of lineplot including indication of first AD diagnosis and cortisol group regression lines: 
#             hippocampal volume between cortisol groups over time

### combine plots into one panel and save

### script author: Silke White, René Mauer
#####################################################################################################################





#####################################################################################################################
######################################## R packages and data import #################################################
#####################################################################################################################


# load R packages
library( package = "dplyr" )
library( package = "ggplot2" )
library( package = "ggpubr" )


# set working directory
setwd( "~/Documents/10_Wirthlab/02_CORTFUNC/02_data" )

# pull data
tbl_data <- readRDS( file = "2022-10-18_data_CORTFUNC_sample.rds" )




#####################################################################################################################
############################# Boxplot: comparison hippocampus volume ################################################
############################## between cortisol groups at baseline ##################################################
#####################################################################################################################


boxplot <- 
  tbl_data %>% 
  filter( VISCODE == "bl" ) %>% 
  ggplot( data = . , 
          mapping = aes( x = CORTISOL_bl_binary , y = Hippocampus_bl_normICV , fill = CORTISOL_bl_binary ) ,
          show.legend = FALSE ) +
  geom_violin( width = 0.5 , trim = FALSE ) +
  geom_boxplot( width = 0.2 , colour = "white" ) +
  geom_jitter( width =  0.1 ) +
  scale_fill_manual( values = c( "#77a7bb" , "#f58f01" ) ) +
  labs( x = "Cortisol group" , y = expression( "Normalized HV " ~ (mm^3) ) ) +
  theme_pubr() +
  theme( legend.position = "none" ,
         axis.text = element_text( size = 20  ) ,
         axis.title = element_text( size = 25  )) 

boxplot





#####################################################################################################################
####################### line plot: comparison hippocampus volume ####################################################
############################## between cortisol over time ###########################################################
#####################################################################################################################

# additionally add regression lines for each cortisol group
lineplot <- 
  tbl_data %>% 
  ggplot( data = . ,
          mapping = aes( x = Month_bl ,
                         y = Hippocampus_percent_change ,
                         colour = CORTISOL_bl_binary ) ) +
  geom_line( mapping = aes( group = RID ) , alpha = 0.3 ) +
  geom_point( data = tbl_data %>% filter( DX == "Dementia" ) ,
              mapping = aes( colour = CORTISOL_bl_binary ) ,
              shape = 17 ,
              size = 2 , 
              show.legend = FALSE ) +
  geom_smooth( mapping = aes( group = CORTISOL_bl_binary ) , 
               method = "lm" , 
               formula = y ~ poly( x = x , degree = 1 ) , 
               size = 2 ) +
  scale_y_continuous( limits = c( -60 , 20 ) , breaks = seq( from = -50 , to = 20 , by = 10 ) ) +
  scale_colour_manual( name = "Cortisol" , 
                       values = c( "#77a7bb" , "#f58f01" ) , labels = c("cortisol low", "cortisol high"),
                       guide = guide_legend( override.aes = list( shape = NA ) ) ) +
  scale_shape_manual( name = "Diagnosis" , breaks = c( "MCI" , "Dementia" ) , values = c( 16 , 17 ) ) +
  labs( x = "Time (months)" , y = "Relative change of normalized HV (%)" ) +
  theme_pubr() +
  theme( legend.position = "top" ,
         axis.text = element_text( size = 20 ) ,
         axis.title = element_text( size = 25  ) ,
         legend.text = element_text( size = 20  ) ,
         legend.title = element_blank( ) ) 

lineplot





#####################################################################################################################
########################### combine plots into one and save #########################################################
#####################################################################################################################


# combine plots into one
figure <- ggarrange( plotlist = list( boxplot , lineplot ) , 
                     labels = c( "A", "B" ) , 
                     nrow = 1 , 
                     ncol = 2 ,
                     font.label = list( size = 25 ) )
figure



# save plot as png-file

figure %>% 
  ggsave( plot = . ,
          filename = paste0(  Sys.Date() , "_figure2_V4" ,".png" ) ,
          device = "png" ,
          path = "~/Documents/10_Wirthlab/02_CORTFUNC/03_data_analysis/02_plots/01_relationship_cortisol-hippo_volume/" ,
          width = 1024 , 
          height = 620 , 
          units = "px" ,
          dpi = 72 )




