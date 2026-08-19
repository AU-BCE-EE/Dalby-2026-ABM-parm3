abm_packages <- function(){
  x<-c('ABM', 'readxl', 'dplyr',
       'lubridate', 'openxlsx', 
       'tidyr')
  lapply(x, require, character.only = TRUE)
}

