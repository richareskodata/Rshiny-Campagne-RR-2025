#Library néssessaaires ------
library(dplyr); library(tidyr); library(readr); library(readxl)
library(forcats); library(lubridate); library(zoo); library(sf)
library(stringr); library(ISOweek);library(purrr);library(stringi)
library(tidyverse);
library(robotoolbox)
#se connecter à la plate-fore Koko ----
kobo_setup(url="https://kf.kobotoolbox.org",
           token = Sys.getenv("MY_TOKEN"))
#se connecter au formulaire kobo ----
asset=kobo_asset(Sys.getenv("MY_UID"))
asset  %>% 
  kobo_asset() %>% 
  kobo_data() %>% 
  write_rds("data/MI_menage.rds")

# supprimer les vars nom utiles --------
MI_menage <- read_rds("data/MI_menage.rds") %>% select(-start, -end ,-`_id`,-uuid,-`__version__`, -instanceID,-`_xform_id_string`,
                                                            -`_uuid`, -rootUuid, -`_status`,-`_submission_time`,-`_validation_status`, -`_submitted_by`,
                                                            -`_attachments`,-Entete, -Tel_agent, -`supervieur-district`,-`gps-beginning_precision`,
                                                       -`gps-beginning_altitude`,-deprecatedID)
MI_menage <- MI_menage %>% rename(
  date_visite = today,
  agent_moniteur = `agent-moniteur-ind`,
  Tel_agent_calc = Tel_agent_calc,
  supervieur_district =`supervieur-district_calc`,
  localite = `Ville-village-quartier`
)

# glimpse(MI_menage)

# glimpse(PVH_facteurs) # voir la structure de la base ----------

saveRDS(MI_menage,"data/MI_menage.rds")