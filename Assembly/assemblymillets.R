
library(tidyverse)
library(tmap)
library(ggtext)


dn<-"~/Dev/Genomics-CIWA/datasets/millet_assemblies_20240322.csv"

df<- dn %>% 
  read.csv() %>% 
  drop_na(Last_geographic_origin) %>% 
  rename(country=Last_geographic_origin, crop=common_name) %>% 
  mutate_if(is.character, as.factor) %>% 
  mutate(country=if_else(country=='USA',"United States",country))

# shapefile datasets ------------------------------------------------------

data("World")
World<-World %>% 
  select(2:4) %>% rename(country=name)

datasets<-inner_join(World, df, by='country')
cartes<-left_join(World, df, by='country')



# var_names<-c("continent", "crop","species")
dts<-datasets %>% 
  st_drop_geometry() %>% 
  select(continent, crop,species) %>% 
  group_by(crop, continent) %>%
  summarise(Species_count = n(),.groups='drop') %>%
  mutate(Freq_species= 100*Species_count / sum(Species_count))
 
  

dts %>% 
  ggplot(aes(crop, Freq_species, fill=continent)) +
  geom_col(show.legend = T)  +
  scale_fill_brewer(palette = "Spectral")+
  scale_x_discrete(labels=c("Finger<br>Millet", "Foxtail <br>  Millet",
                            "Indian Barnyard <br> Millet","Little <br>  Millet", 
                            "Pearl <br>  Millet","Proso <br> Millet", "Sorghum ","Tef"))+
  theme_classic() +
  labs(x="", y="Species Frequency (%)")+
    theme(axis.text.x = element_markdown(size=12), 
          axis.text.y = element_text(face = 'bold', size = 12),
          axis.title.y = element_text(face = 'bold', size = 12),
          legend.position = c(0.079,0.85)) 



ggsave(filename = 'fig_Assembly.png',height = 7,width = 9)


