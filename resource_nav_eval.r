# Project: Resource Navigation Evaluation Survey
# Purpose: Clean and summarize data from resource navigation evaluation survey results
# Created by: Miriam Hartig
# Created on 10/1/2025

# -------------------------------------------------------------------------

library(tidyverse)
library(RPostgreSQL)
library(readxl)
library(janitor)
library(RSQLite)
library(lubridate)
library(openxlsx)
library(purrr)

install.packages("patchwork")
library(patchwork)
install.packages("gt")
library(gt)


# INPUT -------------------------------------------------------------------

data <- read_excel("C:/Users/MiriamHartig/OneDrive - Core Response/Documents/resource navigation/CORE Resource Navigation Evaluation Survey1OCT2025.xlsx")%>%
  clean_names()

# QUESTION 1 --------------------------------------------------------------


hear_about_df <- data%>%
  rename(hear_about = how_did_you_hear_about_core_s_resource_navigation_services_select_all_that_apply)%>%
  transform(hear_about = strsplit(hear_about, ";"))%>%
  unnest(hear_about)%>%
  mutate(hear_about = str_trim(hear_about)) 

  hear_about_df%>%count(hear_about, sort = TRUE)

#PLOT 1##########################
  
  plot1<- ggplot(hear_about_df, aes(fct_rev(fct_infreq(hear_about))))+
    geom_bar(width = 0.6, fill = "#0072B2")+coord_flip()+
    geom_text(stat = 'count',
              aes(label=after_stat(count)),
              hjust = -0.2,                   # Adjust position for horizontal bars
              size = 3.5
    )+
    labs(
      title = "1. How did you hear about CORE’s resource navigation services?(select all that apply)",
      y = "",             # Set the x-axis title (now the y-axis after flip) to blank
      x = ""              # Set the y-axis title (now the x-axis after flip) to blank
    ) +
      theme(
      panel.background = element_blank(),     # Remove the main plot background
      panel.grid.major = element_blank(),     # Remove major grid lines
      panel.grid.minor = element_blank(),
      axis.ticks = element_blank(),
      axis.text.x = element_blank(),
      axis.text.y = element_text(size = 12, color = "black"),
      #plot.title = element_text(hjust = 0.5),
      plot.title.position = "plot" 
    )


# 1 "Saw CORE at emergency shelter, disaster recovery center, community event"     20
# 2 "Saw CORE pod at Altadena Seventh Day Adventists’ parking lot"                 15
# 3 "Saw CORE at emergency shelter, disaster recovery center, community event "     8
# 4 "Word of mouth from other community members"                                    5
# 5 "Referred by other organization"                                                4
# 6 "Online or social media post"                                                   2
# 7 "PCC Extension School"                                                          1


# QUESTION 2 --------------------------------------------------------------

  
where_access_df <- data%>%
  rename(where_access = where_did_you_access_core_s_resource_navigation_services_select_all_that_apply)%>%
  transform(where_access = strsplit(where_access, ";"))%>%
  unnest(where_access)
where_access_df%>%count(where_access, sort = TRUE)

# 1 "Seventh Day Adventist Pod"        19
# 2 "Community Event"                  17
# 3 "FEMA Disaster Recovery Center"    13
# 4 "Emergency shelter "                2
# 5 "Altadena HUB on Woodbury"          1

#PLOT 2##########################

plot2<- ggplot(where_access_df, aes(fct_rev(fct_infreq(where_access))))+
  geom_bar(width = 0.6, fill = "#0072B2")+coord_flip()+
  geom_text(stat = 'count',
            aes(label=after_stat(count)),
            hjust = -0.2,                   # Adjust position for horizontal bars
            size = 3.5
  )+
  labs(
    title = "Where did you access CORE’s resource navigation services? (select all that apply)",
    y = "",             # Set the x-axis title (now the y-axis after flip) to blank
    x = ""              # Set the y-axis title (now the x-axis after flip) to blank
  ) +
  theme(
    panel.background = element_blank(),     # Remove the main plot background
    panel.grid.major = element_blank(),     # Remove major grid lines
    panel.grid.minor = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = 12, color = "black"),
    plot.margin = unit(c(1, 2, 1, 1), "cm"),
    plot.title = element_text(hjust = 0.5),
    plot.title.position = "plot" 
  )

# QUESTION 3 --------------------------------------------------------------

resource_types_df <- data%>%
  rename(resource_types = what_types_of_resources_were_you_seeking_when_you_contacted_core_s_resource_navigation_program_select_all_that_apply)%>%
  transform(resource_types = strsplit(resource_types, ";"))%>%
  unnest(resource_types)
resource_types_df%>%count(resource_types, sort = TRUE)

# 1 "Financial assistance (i.e. grants, cash aid)"                                       37
# 2 "Food assistance (i.e. hot meals, food pantries, groceries, grocery gift cards)"     23
# 3 "Physical resources (i.e. air purifiers, diapers, baby food, hygiene kits, covid…    20
#  4 "Housing "                                                                           15
#  5 "Senior benefits and services"                                                       13
#  6 "Transportation related assistance (i.e. gas cards)"                                 10
#  7 "Rebuilding assistance"                                                               8
#  8 "Legal Aid"                                                                           7
#  9 "Home remediation services"                                                           5
# 10 "Physical/ Mental health services"                                                    5
# 11 "Small business recovery (including tool replacement)"                                4
# 12 "Employment opportunities"                                                            2
# 13 "Bedding, back to school bag-packs,"                                                  1
# 14 "Dental specialist, pet care"                                                         1
# 15 "Housing"                                                                             1
# 16 "Pet Support"                                                                         1
# 17 "Soil Testing"                                                                        1
# 18 "Soil remediation"                                                                    1

# QUESTION 4 --------------------------------------------------------------
#How useful was the information and guidance provided by CORE’s resource navigators?


# QUESTION 5 --------------------------------------------------------------


# QUESTION 6 --------------------------------------------------------------

reasons_unable_df <- data%>%
  rename(reasons_unable = if_you_could_not_access_some_of_the_resources_what_were_the_main_reasons_select_all_that_apply)%>%
  transform(reasons_unable = strsplit(reasons_unable, ";"))%>%
  unnest(reasons_unable)
reasons_unable_df%>%count(reasons_unable, sort = TRUE)
# 1  NA                                                                                   9
# 2 "I was not eligible for the program or service"                                       8
# 3 "The program or service had a waitlist"                                               8
# 4 "I was unable to get in contact with the program or service (e.g., phone not ans…     7
#  5 "The application period was closed"                                                   7
#  6 "The resource did not offer the type of help I was told it would"                     7
#  7 "I had trouble with the application process"                                          3
#  8 "I was not eligible for the program or service "                                      3
#  9 "The location or hours of operation did not work with my schedule"                    2
# 10 "I called 2 months later and spoke to a Lady that was able to help me out. I got…     1
# 11 "I no longer needed the resource or found a different resource on my own"             1
# 12 "I received some financial assistance and food assistance which was invaluable. …     1
# 13 "Not Applicable"                                                                      1
# 14 "Some items were unavailable"                                                         1
# 15 "Some resources were not included in CORE’s list"                                     1


# QUESTION 7 --------------------------------------------------------------
#. If there were needs that the resource navigators could not support you with, what were they?

data%>%
  rename(unmet_needs = if_there_were_needs_that_the_resource_navigators_could_not_support_you_with_what_were_they)%>%
  gt(id = "ID",
     unmet_needs =  "Response")

# QUESTION 8 --------------------------------------------------------------

provided_services_df <- data%>%
  rename(provided_services = what_services_did_core_s_resource_navigators_provide_for_you_select_all_that_apply)%>%
  transform(provided_services = strsplit(provided_services, ";"))%>%
  unnest(provided_services)
provided_services_df%>%count(provided_services, sort = TRUE)

# 1 "Referred me to services or organizations to address my needs (i.e. funding oppo…    19
#  2 "Registered me for cash assistance"                                                  18
#  3 "Told me about available funding opportunities"                                      16
#  4 "Helped me sign up for Disaster Case Management"                                      9
#  5 "Helped fill out forms or applications "                                              6
#  6 "Explained disaster recovery processes to me"                                         5
#  7 "Helped fill out forms or applications"                                               2
#  8 "Apply for food stamps I did do so and I was only eligible for $23.00 per month …     1
# 9 "Food"                                                                                1
# 10 "Food assistance"                                                                     1
# 11 "Laundry - see below"                                                                 1
# 12 "None"                                                                                1
# 13 "Nothing"                                                                             1
# 14 "Sent me links for additional information."                                           1
# 15 "expired resources"                                                                   1




# PRINT -------------------------------------------------------------------

combined_plot <- plot1/plot2

ggsave("combined_plots.pdf", combined_plot, width = 13, height = 7)
