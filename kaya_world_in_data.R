#kaya Canada
library(tidyverse,janitor)

download.file("https://ourworldindata.org/grapher/kaya-identity-co2.csv",destfile="kaya.csv",mode="wb")

kaya<-read_csv("kaya.csv")%>%clean_names()


label_to_plotmath <- function(x) {
  x |>
    str_replace_all("([Cc])o2", "CO[2]") |>   # Co2 → CO[2]
    str_replace_all(" ", "~")                # spaces → plotmath spacing
}




canada_kaya <- kaya %>% filter(entity=="Canada",year>=1990)%>%
  select(-entity,-code,-x900793_annotations)%>% pivot_longer(-year)%>%
  group_by(name)%>%
  arrange(year) %>% 
  mutate(index = value / first(value)-1) %>%
  ungroup()%>%
  mutate(name=gsub("_k_wh","",name),
         name=gsub("_kg_per_kilowatt_hour","",name),
         name=gsub("_kg_per_international","",name),
         name=gsub("_historical","",name),
         name=gsub("annual_","",name),
         name=gsub("_"," ",name),
         name=str_to_title(name),
         name=gsub("Gdp","GDP",name),
         name=gsub("Per","per",name),
         )%>%
  mutate(label=as_factor(label_to_plotmath(name)),
         label=fct_relevel(label,"Population",after=0),
         label=fct_relevel(label,"GDP~per~Capita",after = 1),
         label=fct_relevel(label,"Primary~Energy~Consumption~per~GDP",after = 2),
         label=fct_relevel(label,"CO[2]~Emissions~per~Unit~Energy",after = 3),
  )
         
  




  
ggplot(canada_kaya)+
  geom_line(aes(year,index,colour= label,lty=label),linewidth=1.25)+
  scale_colour_discrete(name = "",labels = scales::label_parse())+
  scale_linetype_discrete(name = "",labels = scales::label_parse())+
  scale_x_continuous(breaks=pretty_breaks(5),expand=c(0,0))+
  scale_y_continuous(breaks=pretty_breaks(5),expand=c(0,0),labels = scales::label_percent())+
  labs(y="Change since 1990",x="")+
  theme_irpp()+
  theme(legend.key.width = unit(2.55, "lines"),
        legend.key.height = unit(1.0, "lines"))+
  guides(colour=guide_legend(nrow=1),linetype=guide_legend(nrow=1))+
  expand_limits(y=c(-.5,.5))

ggsave("images/kaya.png",width=12,height = 5,dpi=300)