########################## Packages & libraries #####################
install.packages("ggplot2") #this is for data visualization & making plots 
library(ggplot2)
install.packages("tidyverse")
library(tidyverse)
install.packages("dplyr")
library(dplyr)
install.packages("ggpmisc")
library(ggpmisc)
install.packages("plotly")
library(plotly)
install.packages("lmerTest") #to run a linear mixed model
library(lmerTest)
install.packages("emmeans") #This is so we can run a post hocs on our lmer
library(emmeans)

############# Rea############# Rea############# Reading in the data file  ###################
setwd("~/Desktop/Rstudio")
E <- read.csv("~/Downloads/ET_Night shift_observations - Rstudio_Trial together_Night (2).csv", header=TRUE)
View(E) #viewing dataset to check that it downloaded 
Urchin_Beavior <- read.csv("urchin_behavior_2026_10_23.csv") # this data frame includes the actual number of urchins in each tank 

############# Data Wrangling  ###################
unique(Urchin_Beavior$Treatment) # We had an extra white spaces in the treatment column 
Urchin_Beavior$Treatment <- trimws(Urchin_Beavior$Treatment) #This function gets rid of any trailing white spaces 
unique(Urchin_Beavior$Treatment) #double check the names are the same 
# need to make cage control name the same 
Urchin_Beavior$Treatment[Urchin_Beavior$Treatment == "Cage Ctrl"] <- "Cage ctrl"

# we need to make a column with the proposrtion of urchins feeding
prop <- Urchin_Beavior |> 
  mutate(Pro_For = Forage/Actual_urch_num) |> 
  filter(Treatment != "Cage ctrl")

############# Data Visualization  ###################

#Scatter plot 
scat <- prop |> # storing scatterplot as scat and using the pipeline function 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Treatment, shape = Site)) + #choose which x value you want for you histogram 
  geom_point() + # make it a histogram
  geom_smooth(method = lm)
scat 

#
    
#Bar plot... this bar plot does not work, need to group and get average and sd of foraging 
#we need the average and SDs grouped by treatment and site 

urch_sum <- prop %>%
  group_by(Treatment, Site) %>%
  summarise(
    avg_prop = mean(Pro_For),
    sd_prop  = sd(Pro_For),
    .groups  = "drop" # Good practice to clean up grouping afterwards
  ) 
urch_sum

#something funky is happening. the cull and lethal kf treatments are out putting NAn, lets run a histogram to see where we're missing data  
hist <- prop |> # storing histogram as histogram and using the pipeline function 
  ggplot(aes(x = Pro_For, color = Treatment)) + #choose which x value you want for you histogram 
  geom_histogram() # make it a histogram
hist

### Barplot 
bar <- urch_sum |> # storing barplot as barplot and using the pipeline function 
  ggplot(aes(x = Treatment, y = avg_prop, color = Treatment, fill = Site)) + #choose which x value you want for you histogram 
  geom_col(position = position_dodge(width = 0.9), color = "black") + # make it a barplot
  geom_errorbar(
  aes(
    ymin = avg_prop - sd_prop, # Lower bound: Mean - 1 SD
    ymax = avg_prop + sd_prop  # Upper bound: Mean + 1 SD
  ),
  position = position_dodge(0.9), # Keeps error bars centered over the correct bar
  width = 0.2                     # Makes the horizontal caps on the error bars narrower
) +
  
  # 3. Clean up the styling
  labs(
    title = "Proportion of Foraging by Treatment and Site",
    x = "Treatment",
    y = "Average Proportion (± SD)"
  ) +
  theme_minimal()
bar ##

        
############# Analysis  ###################
#this just an example 
lmer(chng_kelp ~ urch_num * treatment + Site)

########### Night_Data ##########
############ Re-doing it with corrected data already checked ########

#Packages & libraries 
install.packages("ggplot2") #this is for data visualization & making plots 
library(ggplot2)
install.packages("tidyverse")
library(tidyverse)
install.packages("dplyr")
library(dplyr)

# Reading in the data file  
setwd("~/Desktop/Rstudio")
urch_corr4 <- read.csv("~/Downloads/ET_Night shift_observations - Rstudio_Trial together_Night (2).csv", header=TRUE)
View(urch_corr4) #viewing dataset to check that it downloaded 
urch_corr <- read.csv("urch_corr4.csv") # this data frame includes the actual number of urchins in each tank 
head(urch_corr)

# Data Wrangling  
unique(urch_corr$Treatment) # We had an extra white spaces in the treatment column 
urch_corr$Treatment <- trimws(urch_corr$Treatment) #This function gets rid of any trailing white spaces 
unique(urch_corr$Treatment) #double check the names are the same 
# need to make cage control name the same 
urch_corr$Treatment[urch_corr$Treatment == "Cage Ctrl"] <- "Cage ctrl"

# we need to make a column with the proportion of urchins feeding
prop <- urch_corr |> 
  mutate(Pro_For = Forage/Actual_urch_num) |> 
  mutate(Pro_For_estimate = Forage/Urch_estimate) |> 
  filter(Treatment != "Cage ctrl") |> 
  mutate(Pro_For = replace_na(Pro_For, 0)) |> 
  mutate(Day_Night = "Night") |> #added a night column in for this df
  relocate(Day_Night, .after = Date) #put the day night column in the same column as the day data sheet 

#Scatter plot 
scat <- prop |> # storing scatterplot as scat and using the pipeline function 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Treatment, shape = Site, linetype = Site)) + #choose which x value you want for you histogram 
  geom_point() + # make it a histogram
  geom_smooth(method = lm, se= FALSE) +
  labs(
    title = stringr::str_wrap("Relationship Between Urchin Density and Foraging Proportion Across Sites and Predator Treatments", width = 75),
    x = "Actual Number of Urchins (Urchin Density)",
    y = "Proportion of Urchins Foraging"
  ) 
scat


 

# 2. This line prints it (Make sure there is no + on the line above this!)
scat

  
## lets see it in different panels 
scat_face <- prop |> # storing scatterplot as scat and using the pipeline function 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Treatment, shape = Site)) + 
  geom_point() + 
  geom_smooth(method = lm, se = FALSE) + # Added se = FALSE here to remove the confidence intervals
  facet_wrap(~Treatment) +
  labs(
    title = stringr::str_wrap("Relationship Between Urchin Density and Foraging Proportion Under Consumptive and Non-Consumptive Predator Treatments", width = 76.5),
    x = "Urchin Density",
    y = "Proportion of Urchins Foraging"
  ) +
  stat_poly_eq(
    aes(label = paste(after_stat(eq.label), after_stat(p.value.label), sep = "~~~")), 
    formula = y ~ x,
    parse = TRUE,
    size = 3,
    label.x = "left",                          
    label.y = seq(0.05, 0.40, length.out = 6)  
  )

scat_face <- prop |> 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Site, shape = Treatment)) + 
  geom_point() + 
  geom_smooth(method = lm, se = FALSE) + 
  facet_wrap(~Treatment) +
  scale_color_manual(values = c("darkcyan", "coral", "orchid", "goldenrod")) + 
  labs(
    x = "Urchin Density",
    y = "Proportion of Urchins Foraging"
  ) +
  stat_poly_eq(
    aes(label = paste(after_stat(eq.label), after_stat(p.value.label), sep = "~~~")), 
    formula = y ~ x,
    parse = TRUE,
    size = 2.5,
    label.x = 0.95,                          
    label.y = seq(0.95,0.65, length.out=4)
  ) 

scat_face



#### Bar plot

#summarize the data
urch_sum <- prop %>%
  group_by(Treatment, Site) %>%
  summarise(
    avg_prop = mean(Pro_For),
    sd_prop  = sd(Pro_For),
    .groups  = "drop" # Good practice to clean up grouping afterwards
  ) 
urch_sum

### make the plot  
bar2 <- urch_sum |> # storing barplot as barplot and using the pipeline function 
  ggplot(aes(x = Treatment, y = avg_prop, color = Treatment, fill = Site)) + #choose which x value you want for you histogram 
  geom_col(position = position_dodge(width = 0.9), color = "black") + # make it a barplot
  geom_errorbar(
    aes(
      ymin = avg_prop - sd_prop, # Lower bound: Mean - 1 SD
      ymax = avg_prop + sd_prop  # Upper bound: Mean + 1 SD
    ),
    position = position_dodge(0.9), # Keeps error bars centered over the correct bar
    width = 0.2                     # Makes the horizontal caps on the error bars narrower
  ) +
  
  # 3. Clean up the styling
  labs(
    title = "Proportion of Foraging by Treatment and Site",
    x = "Treatment",
    y = "Average Proportion (± SD)"
  ) +
  theme_minimal()
bar2 


################# summarize broken into day #############
urch_sum_day <- prop %>%
  group_by(Day_numrec, Treatment, Site) %>%
  summarise(
    avg_prop = mean(Pro_For),
    sd_prop  = sd(Pro_For),
    .groups  = "drop" # Good practice to clean up grouping afterwards
  ) 
urch_sum_day

## bar plot by day 

bar_day <- urch_sum_day |> 
  # 1. Change x to Day. Keep fill as Site to compare sites side-by-side.
  ggplot(aes(x = as.factor(Day_numrec), y = avg_prop, fill = Site)) + 
  geom_col(position = position_dodge(width = 0.9), color = "black") + 
  geom_errorbar(
    aes(
      ymin = avg_prop - sd_prop, 
      ymax = avg_prop + sd_prop
    ),
    position = position_dodge(0.9), 
    width = 0.2                     
  ) + 
  # 2. Facet by Treatment instead of Day
  facet_wrap(~ Treatment, nrow = 1) +
  labs(
    title = "Proportion of Foraging by Day and Site",
    x = "Day", # Updated label
    y = "Average Proportion (± SD)"
  ) +
  theme_minimal()
bar_day

bar_day <- urch_sum_day |> 
  # 1. Change x to Day. Keep fill as Site to compare sites side-by-side.
  ggplot(aes(x = as.factor(Day_numrec), y = avg_prop, fill = Site)) + 
  geom_col(position = position_dodge(width = 0.9), color = "black") + 
  geom_errorbar(
    aes(
      ymin = avg_prop - sd_prop, 
      ymax = avg_prop + sd_prop
    ),
    position = position_dodge(0.9), 
    width = 0.2                     
  ) + 
  # 2. Facet by Treatment instead of Day
  facet_wrap(~ Treatment, nrow = 1) +
  labs(
    title = "Proportion of Foraging by Night and Site",
    x = "Day", # Updated label
    y = "Average Proportion (± SD)"
  ) +
  scale_fill_manual(values = c("darkcyan","coral"))
  theme_minimal()
bar_day

 
###########
urchday <- prop %>%
  group_by(Treatment, Site) %>%
  summarise(
    avg_prop = mean(Pro_For),
    sd_prop  = sd(Pro_For),
    .groups  = "drop" # Good practice to clean up grouping afterwards
  ) 
urchday
### make the plot  
bar2 <- urchday |> # storing barplot as barplot and using the pipeline function 
  ggplot(aes(x = Treatment, y = avg_prop, color = Treatment, fill = Site)) + #choose which x value you want for you histogram 
  geom_col(position = position_dodge(width = 0.9), color = "black") + # make it a barplot
  geom_errorbar(
    aes(
      ymin = avg_prop - sd_prop, # Lower bound: Mean - 1 SD
      ymax = avg_prop + sd_prop  # Upper bound: Mean + 1 SD
    ),
    position = position_dodge(0.9), # Keeps error bars centered over the correct bar
    width = 0.2                     # Makes the horizontal caps on the error bars narrower
  ) +
  
  # 3. Clean up the styling
  labs(
    title = "Proportion of Foraging by Treatment and Site",
    x = "Treatment",
    y = "Average Proportion (± SD)"
  ) +
  theme_minimal()
bar2 


urchday <- prop %>%
  group_by(Day_numrec, Treatment, Site) %>%
  summarise(
    avg_prop = mean(Pro_For),
    sd_prop  = sd(Pro_For),
    .groups  = "drop" # Good practice to clean up grouping afterwards
  ) 
urchday

bar_day <- urchday |> 
  # 1. Change x to Day. Keep fill as Site to compare sites side-by-side.
  ggplot(aes(x = as.factor(Day_numrec), y = avg_prop, fill = Site)) + 
  geom_col(position = position_dodge(width = 0.9), color = "black") + 
  geom_errorbar(
    aes(
      ymin = avg_prop - sd_prop, 
      ymax = avg_prop + sd_prop
    ),
    position = position_dodge(0.9), 
    width = 0.2                     
  ) + 
  # 2. Facet by Treatment instead of Day
  facet_wrap(~ Treatment, nrow = 1) +
  labs(
    title = "Proportion of Foraging by Day and Site",
    x = "Day", # Updated label
    y = "Average Proportion (± SD)"
  ) +
  theme_minimal()
bar_day


############# Day_Data ###########

########### Packages & libraries ###########
install.packages("ggplot2") 
library(ggplot2)
install.packages("tidyverse")
library(tidyverse)
install.packages("dplyr")
library(dplyr)

######## Reading in the Day data observations ###########
Corrected_day_data<- read.csv("Corrected_day_data.csv") # Why is the last two columns that...
View(Corrected_day_data)


# We need to make a column with the proportion of urchins feeding
day_prop <- Corrected_day_data |> 
  mutate(Pro_For = Forage/Actual_urch_num) |> 
  mutate(Pro_For_estimate = Forage/Urch_estimate) |> 
  filter(!grepl("cage", Treatment, ignore.case = TRUE)) |>
  mutate(Pro_For = replace_na(Pro_For, 0)) 
unique(day_prop$Treatment) #double check the names


############# Scatter plot ###########
scat_day <- day_prop |> # storing scatterplot as scat and using the pipeline function 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Treatment, shape = Site, linetype = Site)) + #choose which x value you want for you histogram 
  geom_point() + # make it a histogram
  geom_smooth(method = lm, se= FALSE) +
  labs(
    title = stringr::str_wrap("Relationship Between Urchin Density and Foraging Proportion Across Sites and Predator Treatments", width = 75),
    x = "Actual Number of Urchins (Urchin Density)",
    y = "Proportion of Urchins Foraging"
  ) 
scat_day

######### Make sure to ask Hannah on this part #########
scat_day <- day_prop |> 
  dplyr::filter(is.finite(Actual_urch_num), is.finite(Pro_For)) |> 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Treatment, shape = Site, linetype = Site)) + 
  geom_point() + 
  geom_smooth(method = lm, se = FALSE) +
  labs(
    title = stringr::str_wrap("Relationship Between Urchin Density and Foraging Proportion Across Sites and Predator Treatments", width = 75),
    x = "Actual Number of Urchins (Urchin Density)",
    y = "Proportion of Urchins Foraging"
  ) 
scat_day


###### Scatter plot.seperated by treatments ##########
scat_face <- day_prop |> # storing scatterplot as scat and using the pipeline function 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Treatment, shape = Site)) + 
  geom_point() + 
  geom_smooth(method = lm, se = FALSE) + # Added se = FALSE here to remove the confidence intervals
  facet_wrap(~Treatment) +
  labs(
    title = stringr::str_wrap("Relationship Between Urchin Density and Foraging Proportion Under Consumptive and Non-Consumptive Predator Treatments", width = 76.5),
    x = "Urchin Density",
    y = "Proportion of Urchins Foraging"
  ) +
  stat_poly_eq(
    aes(label = paste(after_stat(eq.label), after_stat(p.value.label), sep = "~~~")), 
    formula = y ~ x,
    parse = TRUE,
    size = 3,
    label.x = "left",                          
    label.y = seq(0.05, 0.40, length.out = 6)  
  )

scat_face <- day_prop |> 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Site, shape = Treatment)) + 
  geom_point() + 
  geom_smooth(method = lm, se = FALSE) + 
  facet_wrap(~Treatment) +
  scale_color_manual(values = c("darkcyan", "coral", "orchid", "goldenrod")) + 
  labs(
    x = "Urchin Density",
    y = "Proportion of Urchins Foraging"
  ) +
  stat_poly_eq(
    aes(label = paste(after_stat(eq.label), after_stat(p.value.label), sep = "~~~")), 
    formula = y ~ x,
    parse = TRUE,
    size = 2.5,
    label.x = 0.95,                          
    label.y = seq(0.95,0.65, length.out=4)
  ) 

scat_face

####### Check with Hannah ######
scat_face <- day_prop |> 
  dplyr::filter(is.finite(Actual_urch_num), is.finite(Pro_For)) |> 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Site, shape = Treatment)) + 
  geom_point() + 
  geom_smooth(method = lm, se = FALSE) + 
  facet_wrap(~Treatment) +
  scale_color_manual(values = c("darkcyan", "coral", "orchid", "goldenrod")) + 
  labs(

    y = "Proportion of Urchins Foraging"
  ) +
  stat_poly_eq(
    aes(label = paste(after_stat(eq.label), after_stat(p.value.label), sep = "~~~")), 
    formula = y ~ x,
    parse = TRUE,
    size = 2.5,
    label.x = 0.95,                          
    label.y = seq(0.95, 0.65, length.out = 4)
  ) 

scat_face

############# lmer of day & night  #############

both <- rbind(prop, day_prop)
write.csv(both, "day_night_dataformodel_nov202026.csv", row.names = FALSE) #store as a CSV 

model <- lmer(Pro_For ~ Actual_urch_num + Treatment + Site + Day_Night + (1|Tank) + (1|Trial), data = both)
summary(model)

emmeans(model, pairwise ~ Treatment)
emmeans(model, pairwise ~ Site)
emmeans(model, pairwise ~ Day_Night)
#face=t_wrap 
#facet_grid

# 1. Add the "Night" label to night_prop
night_prop <- urch_corr |> 
  dplyr::mutate(Time_of_Day = "Night")

# 2. Add the "Day" label to day_prop (skip if day_prop already has this exact column)
day_prop <- Corrected_day_data |> 
  dplyr::mutate(Time_of_Day = "Day")

day_prop$Day_Night <- NULL

# 3. Combine both into one dataframe
combined_prop <- dplyr::bind_rows(day_prop, night_prop)

scat_diel <- combined_prop |> 
  dplyr::filter(is.finite(Actual_urch_num), is.finite(Pro_For)) |> 
  ggplot(aes(x = Actual_urch_num, y = Pro_For, color = Site)) + 
  geom_point() + 
  geom_smooth(method = lm, se = FALSE) + 
  facet_grid(Time_of_Day ~ Treatment) + 
  scale_color_manual(values = c("darkcyan", "coral", "orchid", "goldenrod")) + 
  labs(
    title = stringr::str_wrap("Day vs. Night Urchin Density and Foraging Proportion Across Sites and Predator Treatments", width = 75),
    x = "Urchin Density",
    y = "Proportion of Urchins Foraging"
  ) +
  stat_poly_eq(
    aes(label = paste(after_stat(eq.label), after_stat(p.value.label), sep = "~~~")), 
    formula = y ~ x,
    parse = TRUE,
    size = 2.2,
    label.x = "right",                          
    label.y = "top"
  )

scat_diel


