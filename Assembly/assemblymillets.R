library(tidyverse)
library(tmap)
library(sf)
library(ggtext)


dn<-"~/Desktop/Genomics-CIWA/datasets/millet_assemblies_20240927.csv"


df<- dn %>% 
  read.csv() %>% 
  rename(country=Last_geographic_origin, crop=common_name) %>% 
  mutate_if(is.character, as.factor) %>% 
  mutate(country=if_else(country=='USA',"United States",country))

# shapefile datasets ------------------------------------------------------

data("World")
World<-World %>% 
  select(2:4) %>% rename(country=name)

datasets<-inner_join(World, df, by='country')
cartes<-left_join(World, df, by='country')



var_names<-c("continent", "crop","species")
dts<-datasets %>% 
  st_drop_geometry() %>% 
  select(continent, crop,species) %>% 
  group_by(crop, continent) %>%
  summarise(Count = n(),.groups='drop') 
# %>%mutate(Freq_species= 100*Species_count / sum(Species_count))

# Kodo millet and Japanese barnyard millet should be count of 0
dts[7, "Count"] <- 0
dts[6, "Count"] <- 0

dts %>% 
  ggplot(aes(x = fct_infreq(crop, Count), y = Count, fill=continent)) +
  geom_col(show.legend = T)  +
  scale_fill_brewer(palette = "Paired")+
  theme_classic() +
  labs(x="", y="Number of Assemblies", fill="Continent")+
  scale_x_discrete(labels=c("Sorghum", "Proso <br> Millet", "Pearl <br>  Millet", "Foxtail <br>  Millet", "Finger<br>Millet", "Teff", "Fonio", 
                            "Indian <br> Barnyard <br> Millet", "Little <br>  Millet", "Japanese <br> Barnyard <br> Millet", "Kodo <br> Millet"))+
    theme(axis.text.x = element_markdown(size=12), 
          axis.text.y = element_text(face = 'bold', size = 12),
          axis.title.y = element_text(face = 'bold', size = 16),
          legend.position = c(0.95,0.85)) 



ggsave(filename = 'fig_Assembly_20240927.png',height = 7,width = 9)


