#Galaxy Challenge (8-11-26)
#exploring spectroscopic observations of 486 nearby galaxies from the 
#Palomar Spectroscopic Survey

require(tidyverse)

#Questions
#What types of nuclear activity are most common, and how does that vary with 
##galaxy morphology (spirals vs. ellipticals)?
#Can you recreate the classic BPT diagnostic diagram using the emission-line ratios? 
##Where do the different activity types fall?
#Is there a relationship between a galaxy's velocity dispersion 
##(a proxy for central mass) and the type of nuclear activity it hosts?
#Which galaxy morphological types are most likely to host Seyfert nuclei vs. LINERs?


palomar_emission_lines = readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-08-11/palomar_emission_lines.csv')
palomar_survey = readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-08-11/palomar_survey.csv')


#Question One ----
#What types of nuclear activity are most common, and how does that vary with 
##galaxy morphology (spirals vs. ellipticals)?

nuclear_activity = palomar_survey |>
  select(galaxy_name, hubble_type, activity_type, activity_subtype)

nuclear_activity |>
  ggplot()