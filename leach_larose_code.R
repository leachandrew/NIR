library(tidyverse)
library(janitor)
library(cansim)
library(scales)
library(zoo)
library(ggrepel)

# emissions inventory data

#NIR data
get_new_nir<-function() {
  download.file(
    "https://data-donnees.az.ec.gc.ca/api/file?path=/substances%2Fmonitor%2Fcanada-s-official-greenhouse-gas-inventory%2FB-Economic-Sector%2FEN_GHG_Econ_Can_Prov_Terr.csv",
    destfile = "canada_ghg_2025.csv",mode="wb")
  
  nir_full<-read.csv("canada_ghg_2025.csv",stringsAsFactors = F)
  main_sectors<-c(
    "Oil and Gas",        
    "Electricity",                                         
    "Transportation",
    "Heavy Industry",
    "Buildings",
    "Agriculture",
    "Waste",
    "Coal Production",
    "Light Manufacturing",
    "Construction",
    "Forest Resources")
  
  nir_full<-nir_full %>% 
    #rename(Sector=Category,Sub.sector=Sub.category,Sub.sub.sector=Sub.sub.category)%>%
    mutate(prov=as.factor(Region),
           prov=fct_recode(prov,"AB"="Alberta",
                           "BC"="British Columbia",
                           "NL"="Newfoundland and Labrador",
                           "MB"="Manitoba",
                           "SK"="Saskatchewan",
                           "NS"="Nova Scotia",
                           "ON"="Ontario",
                           "NT"="Northwest Territories",
                           "QC"="Quebec",
                           "NU"="Nunavut",
                           "NB"="New Brunswick",
                           "YT"="Yukon",
                           "PE"="Prince Edward Island",
                           "NT & NU"="Northwest Territories and Nunavut"),
           prov=fct_collapse(prov,
                             "TERR" = c("NT", "NU","YT","NT & NU"),
                             "ATL" = c("NL", "NB","NS","PE")),
           prov=fct_relevel(prov,c("Canada" ,"BC","AB" ,"SK","MB", "ON",     "QC" ,  "ATL" ,   "TERR"  )),
           CO2eq=as.numeric(CO2eq)/1000 #convert to Mt
    )%>%clean_names()
  
  new_nir<-nir_full %>% mutate(
    #need to collapse new subsector structure
    sector=case_when(
      (sector!="")&(sub_sector=="")&(sub_sub_sector=="") ~ sector, #both subs are blank
      (sub_sector!="")&(sub_sub_sector=="") ~ sub_sector, #just sub_sub is blank
      (sub_sub_sector!="") ~ sub_sub_sector, #sub_sub exists
      (sector=="") ~ source
    ),
    #fix territories inventory
    NULL)%>%
    mutate(sector=factor(sector),
           sector=fct_collapse(sector,"Inventory Total"=
                                 c("Territories Inventory Total","Inventory Total","Territory Inventory Total","Territorial Inventory Total","Provincial Inventory Total"))
    )%>%
    group_by(year, prov,sector) %>% summarize(GHGs=sum(as.numeric(co2eq),na.rm = T)) %>% ungroup()%>%
    select(sector,prov,year,GHGs)%>%#filter(!is.na(GHGs))%>%
    mutate(sector=fct_collapse(sector,
                               "Transportation" = c("Transport","Transportation"),
                               "Oil Sands" = c("Oil Sands","Oil Sands (Mining, In-situ, Upgrading)"),
                               "Oil Sands In Situ" = c("In-situ","Bitumen In Situ","In-situ Bitumen","In-Situ"),
                               "Oil Sands Mining" = c("Mining and Extraction","Bitumen Mining","Oil Sands Mining and Extraction"),
                               "Oil Sands Upgrading" = c("Upgrading","Bitumen Upgrading"),
                               "Total, Canada" = c("Total","GHG TOTAL","National Inventory Total")))
  
  #re-order east to west
  new_nir$prov<-factor(new_nir$prov, levels=c("Canada" ,"BC","AB" ,"SK","MB", "ON",     "QC" ,  "ATL" ,   "TERR"  ))
  
  new_nir
}


#here, we want to use the new inventory data
new_nir<-get_new_nir()



#graphing targets as share of emissions by year

level_2005 <- new_nir %>% 
  filter(prov == "Canada",
         sector == "Total, Canada",
         year == 2005) %>% 
  pull(GHGs)




#40-45% below 2005 levels by 2030 and to 45-50% below 2005 levels by 2035

new_nir %>% filter(prov=="Canada",
                   sector=="Total, Canada")%>%
  select(year,GHGs)%>%
  mutate(level_2005=level_2005,
         high_2030=level_2005*.6,
         low_2030=level_2005*.55,
         high_2035=level_2005*.55,
         low_2035=level_2005*.5)%>%
  ggplot()+
  geom_ribbon(aes(x=year,ymin=1-low_2030/GHGs,ymax=1-high_2030/GHGs,fill="Canada's 2030 Target (40-45% below 2005 levels)"))+
  geom_ribbon(aes(x=year,ymin=1-low_2035/GHGs,ymax=1-high_2035/GHGs,fill="Canada's 2035 Target (45-50% below 2005 levels)"))+
  scale_y_continuous(labels = scales::percent,expand=c(0,0))+
  scale_x_continuous(expand=c(0,0),breaks = pretty_breaks(30))+
  scale_fill_manual("",values=c("#6AA84F", "#C04B3F"))+
  expand_limits(y=0.20)+
  labs(y="Target Implied Reductions Relative to Year X",
       x="")+
  theme_irpp()+theme(axis.text.x = element_text(angle = 90,hjust=1,vjust=0.5))

# Figure 4
ggsave("images/target_years.png",height = 4,width = 9,bg="white",dpi=300)



#get population data
get_pop_data<-function(){
  #Cansim 17-10-0005-01
  pop_data<-get_cansim(1710000501)%>% filter(Gender=="Total - gender",`Age group`=="All ages")%>%
    clean_names()%>%
    mutate(prov=as.factor(geo),
           code=fct_recode(prov,"AB"="Alberta",
                           "BC"="British Columbia",
                           "NL"="Newfoundland and Labrador",
                           "MB"="Manitoba",
                           "SK"="Saskatchewan",
                           "NS"="Nova Scotia",
                           "ON"="Ontario",
                           "NT"="Northwest Territories",
                           "QC"="Quebec",
                           "NU"="Nunavut",
                           "NB"="New Brunswick",
                           "YT"="Yukon",
                           "PE"="Prince Edward Island",
                           "NT & NU"="Northwest Territories and Nunavut",
                           "NT & NU"="Northwest Territories including Nunavut"),
           prov_name=geo,
           prov_pop=value,year=ref_date,
           code=fct_collapse(code,
                             "TERR" = c("NT", "NU","YT","NT & NU"),
                             "ATL" = c("NL", "NB","NS","PE")))%>%
    select(year,prov_name,code,prov_pop)%>% group_by(year,code)%>%summarize(prov_pop=sum(prov_pop))%>%
    ungroup()
  
  save(file="data/pop_data.Rdata",pop_data)
  
  #population projections
  
  #  pop_proj<-get_cansim("1710011501")
  
}

get_pop_data()
load(file = "data/pop_data.Rdata")




#get gdp data
get_gdp_data<-function(){
  #Cansim 36-10-0402-02
  gdp_data<-get_cansim("36-10-0222-01")%>% filter(Estimates=="Final consumption expenditure",
                                                  Prices=="Chained (2017) dollars",
                                                  GEO!="Outside Canada")%>%
    mutate(prov=as.factor(GEO),
           code=fct_recode(prov,"AB"="Alberta",
                           "BC"="British Columbia",
                           "NL"="Newfoundland and Labrador",
                           "MB"="Manitoba",
                           "SK"="Saskatchewan",
                           "NS"="Nova Scotia",
                           "ON"="Ontario",
                           "NT"="Northwest Territories",
                           "QC"="Quebec",
                           "NU"="Nunavut",
                           "NB"="New Brunswick",
                           "YT"="Yukon",
                           "PE"="Prince Edward Island",
                           "NT & NU"="Northwest Territories and Nunavut",
                           "NT & NU"="Northwest Territories including Nunavut"),
           prov_name=GEO,
           code=fct_collapse(code,
                             "TERR" = c("NT", "NU","YT","NT & NU"),
                             "ATL" = c("NL", "NB","NS","PE")))%>%
    select(year=REF_DATE,prov_name,code,prov_gdp=VALUE)%>% group_by(year,code)%>%summarize(prov_gdp=sum(prov_gdp,na.rm=T))
  
  save(file="data/gdp_data.Rdata",gdp_data)
}


get_gdp_data()
load(file = "data/gdp_data.Rdata")


#top level sectors - other sector levels are subsectors or sub-sub-sectors
main_sectors<-c(
  "Oil and Gas",        
  "Electricity",                                         
  "Transportation",
  "Heavy Industry",
  "Buildings",
  "Agriculture",
  "Waste",
  "Coal Production",
  "Light Manufacturing",
  "Construction",
  "Forest Resources")

attn_sectors<-c(
  "Oil and Gas",        
  "Electricity",                                         
  "Transportation",
  "Heavy Industry",
  "Buildings",
  "Agriculture",
  "Waste"
  #"Coal Production",
  #"Light Manufacturing",
  #"Construction",
  #"Forest Resources"
)



NIR_natl<-filter(new_nir,prov=="Canada")
NIR_natl$year<-as.numeric(NIR_natl$year)
NIR_natl<-merge(filter(NIR_natl,sector %in% main_sectors),pop_data,by.x=c("prov","year"),by.y=c("code","year"))
NIR_natl$per_cap<-NIR_natl$GHGs/NIR_natl$prov_pop

NIR_natl<-NIR_natl %>% mutate(
  sector=as.factor(sector),
  sector=fct_other(sector,keep = attn_sectors)
)%>%group_by(sector,year,prov)%>%
  summarize(prov_pop=first(prov_pop),
            GHGs=sum(GHGs),
            per_cap=GHGs/prov_pop)%>%
  group_by(year)%>%
  mutate(natl_total=sum(GHGs,na.rm = T))%>% ungroup()%>%
  mutate(share=round(GHGs/natl_total*100,1))


labs_nir<-function(graph_title="GHG Emissions Data",graph_years="1990-2023"){
  labs(caption="Source: Environment Canada National Inventory Report (2025), graph by @andrew_leach",
       title=paste(graph_title,graph_years,sep=", "))
  
}



ggplot(filter(NIR_natl,sector!="National Inventory Total"))+
  geom_area(aes(year,GHGs,group=sector,fill=sector),color="black",size=0.5)+
  #scale_fill_manual("",values = plot_palette,guide = "legend")+
  scale_fill_manual("",values = c(
    "Agriculture" = "#6AA84F",
    "Buildings" = "#C04B3F",
    "Electricity" = "#005CB9",
    "Heavy Industry" = "#A4A4A4",
    "Oil and Gas" = "grey20",
    "Transportation" = "#F1C232",
    "Waste" = "#7F8C3A",
    "Other" = "#8E7CC3"
    
  ))+
  scale_colour_manual("",values="black",guide = "legend")+
  scale_x_continuous(breaks=pretty_breaks(n=16), expand = c(0,0))+
  scale_y_continuous(breaks=pretty_breaks(n=10), expand = c(0,0))+
  guides(fill=guide_legend(nrow =1,byrow=FALSE),color=guide_legend(nrow =1,byrow=FALSE))+
  #theme_nir()+
  theme_irpp()+
  #labs_nir("Canadian GHG Emissions","1990-2023")+
  labs(x=NULL,y=expression('Annual GHG Emissions  '*'(Mt CO'[2]*'e)'),
  )
#Fig 11
ggsave("images/nir_natl.png",width=11,height=5,bg="white",dpi=300)


#Environment Canada Emissions Projection Data

build_proj_data<-function(){
  
  
  #End 2025 Projections Data
  proj_data_2025<-read.csv("data/ec_projections_2025.csv",skip = 0,na = "-",fileEncoding = "Latin1", check.names = F) %>% 
    clean_names()%>%#select(-c(2,4,6,8,10,12,14,28)) %>%
    #pivot_longer(-c(1:7),names_to = "year",values_to = "emissions")%>%
    rename(scenario=i_scenario)%>%filter(scenario!="n/a")%>%
    mutate(
      scenario = if_else(
        substr(scenario, 1, 4) == "2025",
        scenario,
        paste0("2025 ", scenario)
      ),
      scenario=gsub("2025 National Inventory Report 2025","NIR 2025",scenario),
      economic_sector=gsub("Electricity and Steam","Electricity",economic_sector),
      year=as.numeric(year),
      emissions=as.numeric(value))%>%
    select(region,scenario,sector=economic_sector,subsector_level_1,subsector_level_2,subsector_level_3,unit=units,year,emissions)
  

  #load 2019 detailed projections data
  #file_loc<-"http://data.ec.gc.ca/data/substances/monitor/canada-s-greenhouse-gas-emissions-projections/Previous-Projections-Precedentes/2019/GHG-GES/detailed_GHG_emissions_GES_detaillees.csv"
  #download.file(file_loc,destfile="data/ec_projections_2019.csv",mode = "wb")
  
  proj_data_2019<-
    read_csv("data/ec_projections_2019.csv",skip = 0,na = "-",col_types = cols(.default = "c")) %>%
    clean_names()%>%select(-c(2,4,6,8,10,12,14,28)) %>%
    mutate_if(is.double,as.character()) %>%
    pivot_longer(-c(1:7),names_to = "year",values_to = "emissions")%>%
    mutate(year=gsub("x","",year),emissions=gsub("-","0",emissions),year=as.numeric(year),emissions=as.numeric(emissions))
  names(proj_data_2019)<-c("region","scenario","sector","subsector_level_1","subsector_level_2","subsector_level_3","unit","year","emissions")
  
  proj_data<-proj_data_2025 %>% bind_rows(proj_data_2019)
  
  proj_data_natl<<-proj_data_2025 %>% bind_rows(proj_data_2019)%>%
    filter(region=="Canada",grepl("otal",sector))%>%
    mutate(prov=as.factor(region))%>%
    filter(!grepl("NIR",scenario))%>%
    bind_rows(NIR_natl%>%
                select(sector,year=year,prov=prov,emissions=GHGs)%>%
                group_by(year,prov) %>% summarise(emissions=sum(emissions))%>% ungroup()%>%
                mutate(scenario="NIR 2025",sector="Total (excluding LULUCF accounting contribution)"))
  
  
  
  proj_data<-proj_data %>% 
    filter(!sector%in%c("International Emissions","n/a","WCI Credits"))%>%
    mutate(prov=as.factor(region),
           prov=fct_recode(prov,"AB"="Alberta",
                           "BC"="British Columbia",
                           "NL"="Newfoundland and Labrador",
                           "MB"="Manitoba",
                           "SK"="Saskatchewan",
                           "NS"="Nova Scotia",
                           "ON"="Ontario",
                           "NT"="Northwest Territory",
                           "NT"="Northwest Territories",
                           "QC"="Quebec",
                           "NU"="Nunavut",
                           "NB"="New Brunswick",
                           "YT"="Yukon Territory",
                           "YT"="Yukon",
                           "PE"="Prince Edward Island",
                           "NU"="Nunavut"
           ),
           prov=fct_collapse(prov,
                             "TERR" = c("NT", "NU","YT","NT & NU")
                             ,"ATL" = c("NL", "NB","NS","PE")
                             #,"OTHER ATL" = c("NL", "NB","PE")
           ))%>%
    select(year,prov,region,scenario,emissions,sector)%>% group_by(year,prov,sector,scenario)%>%summarize(emissions=sum(emissions,na.rm = T)) %>%ungroup()
  
  
  #strip out nir from this csv, build new NIR
  NIR_data<-filter(new_nir,prov!="Canada")%>% mutate(year=as.numeric(year))
  
  proj_data<-proj_data%>% 
    filter(!grepl("NIR",scenario))%>%
    filter(!grepl("Total",sector))%>%
    filter(!grepl("NBCS",sector))%>%
    bind_rows(NIR_data %>%
                filter(sector %in% main_sectors)%>%
                mutate(sector=fct_other(sector,
                                        keep=c("Agriculture","Buildings","Electricity","Heavy Industry","Oil and Gas","Transportation"),                        
                                        other_level = "Waste and Others"
                ))%>%
                select(sector,year=year,prov=prov,emissions=GHGs)%>%
                group_by(year,prov,sector) %>% summarise(emissions=sum(emissions))%>% ungroup()%>%
                mutate(scenario="NIR 2025")
    )
  
  
  
  #set terr agriculture equal to zero in years it doesn't appear
  
  
  terr_ag_fix<-as_tibble(x=seq(1990,2023,1))%>% rename(year=value) %>% left_join(proj_data %>% filter(prov=="TERR",sector=="Agriculture",scenario=="NIR 2025")%>%
                                                                                   select(year,prov,sector,emissions))%>%
    mutate(emissions=na.fill(emissions,0),prov="TERR",sector="Agriculture",scenario="NIR 2025")
  
  
  proj_data<-proj_data %>% filter(!((prov=="TERR")&(sector=="Agriculture") &(scenario=="NIR 2025"))) %>% bind_rows(terr_ag_fix)
  
  
  #terr<-proj_data %>% filter(prov=="TERR", scenario %in% c(inventory,project_case),sector=="Transportation")
  
  #figure out allocation rules from LLM Thesis.
  get_pop_proj<-function(){
    #load population projections
    get_pop_proj<-get_cansim("17-10-0057-01") #17-10-0005-01
    pop_proj<-get_pop_proj%>%clean_names()%>%
      filter(projection_scenario=="Projection scenario M1: medium-growth",
             gender=="Total - gender",
             age_group=="All ages"
      )%>%
      select(year=ref_date,prov=geo,pop=value)
    pop_proj<-pop_proj%>%
      mutate(prov=as_factor(prov),pop=as.numeric(gsub(",","",pop)),
             prov=fct_recode(prov,"AB"="Alberta",
                             "BC"="British Columbia",
                             "NL"="Newfoundland and Labrador",
                             "MB"="Manitoba",
                             "SK"="Saskatchewan",
                             "NS"="Nova Scotia",
                             "ON"="Ontario",
                             "NT"="Northwest Territories",
                             "QC"="Quebec",
                             "NU"="Nunavut",
                             "NB"="New Brunswick",
                             "YT"="Yukon",
                             "PE"="Prince Edward Island",
                             "NU"="Nunavut"
             ),
             prov=fct_collapse(prov,
                               "TERR" = c("NT", "NU","YT","NT & NU")
                               ,"ATL" = c("NL", "NB","NS","PE")
                               #,"OTHER ATL" = c("NL", "NB","PE")
             ))%>%
      select(year,prov,pop)%>% group_by(year,prov)%>%
      summarize(pop=sum(pop)*1000, .groups = "drop")
    save(pop_proj,file="pop_proj.Rdata")
  }  
  #get_pop_proj()
  load(file="pop_proj.Rdata")
  pop_merge<-pop_data%>%select(year=year,prov=code,pop=prov_pop) %>%
    bind_rows(pop_proj%>%filter(year<=2035,year>2025))%>%mutate(year=as.numeric(year))
  
  
  proj_data<-
    #testing<-
    proj_data %>% left_join(pop_merge,by=c("prov","year"))
  
  proj_data<-proj_data %>%#filter(prov!="TERR")%>%
    mutate(prov=factor(prov, levels=c("Canada" ,"BC","AB" ,"SK","MB", "ON",     "QC" ,  "ATL" ,   "TERR"  )))
  
  proj_data
}

proj_data<-build_proj_data()

inventory="NIR 2025"
project_case<-"2025 With Measures Scenario"
nir_year<-2023

inventory_totals<-
  proj_data %>%
  filter(scenario=="NIR 2025")%>%
  group_by(prov,year)%>%
  summarize(total_ghgs=sum(emissions),per_cap=sum(emissions)/first(pop)*10^6)%>%
  ungroup()

sector_totals<-
  proj_data %>%
  filter(scenario=="NIR 2025")%>%
  group_by(sector,year)%>%
  summarize(total_ghgs=sum(emissions))%>%
  ungroup()


inv_subtitle<-paste("2025 National Inventory (1990-2023)",sep="")
proj_subtitle<-paste(inv_subtitle," emissions and 2025 With Measures Scenario projections (2024-2035, lighter fill)",sep="")
proj_caption<-"Source: Environment and Climate Change Canada. Graph by @andrew_leach."
proj_plain<- labs(x=NULL,y=expression('Annual Emissions  '*'(MtCO'[2]*'e)'),
                  #title="Canadian GHG Emissions by Province",
                  #subtitle=proj_subtitle,
                  #caption=proj_caption,
                  NULL)

proj_labs<-function(title="Canadian GHG Emissions by Province",subtitle=proj_subtitle,caption=proj_caption){
  labs(x=NULL,y=expression('Annual Emissions  '*'(MtCO'[2]*'e)'),
       title=title,
       subtitle=subtitle,
       caption=caption,
       NULL)
}


prov_plot<-  
  ggplot(data = proj_data %>% filter(scenario%in% c(inventory,project_case) & prov !="Canada"))+
  geom_area(data=filter(proj_data,emissions>0 & scenario%in% c(inventory,project_case) & prov !="Canada" & year<=nir_year),
            aes(year,emissions,fill=sector),color="black",position = "stack",size=0.5,alpha=.8)+
  facet_wrap( ~ prov,nrow = 1)+
  scale_x_continuous(breaks=pretty_breaks(n=7))+
  scale_fill_manual("",values = c(
    "Agriculture" = "#6AA84F",
    "Buildings" = "#C04B3F",
    "Electricity" = "#005CB9",
    "Heavy Industry" = "#A4A4A4",
    "Oil and Gas" = "grey20",
    "Transportation" = "orange",
    "Waste and Others" = "#9B8FB2"
  ))+
  scale_colour_manual("",values="black",guide = "legend")+
  guides(fill=guide_legend(nrow=1))+
  theme_irpp()+theme(axis.text.x = element_text(size = 12, colour = "black", angle = 90,hjust=1,vjust=0.5))+
  proj_labs(title=NULL,subtitle = NULL)+
  #theme(legend.position = c(.9,.8))+
  labs(caption=NULL)+
  NULL
prov_plot
#Figure 1
ggsave(filename = "images/inventory_prov_plain.png",plot = prov_plot,
       dpi = 300,width=11, height=6,bg="white")



prov_plot+
  geom_area(data = proj_data %>% filter(scenario%in% c(inventory,project_case) & prov !="Canada" )%>%
              filter((scenario==project_case & year>nir_year)|(scenario==inventory & year<=nir_year)),
            aes(year,emissions,fill=sector),color="black",position = "stack",size=0.1,alpha=.4)+
  geom_segment(data=inventory_totals %>% filter(year==nir_year),
               aes(x=nir_year,xend=nir_year,y=0,yend=total_ghgs,lty="Transition to projections"))+
  labs(title = NULL,subtitle = NULL,caption = NULL)+
  scale_linetype_manual("",values="22")
#Figure 8
ggsave("images/inventory_proj_plain.png",dpi = 300,width=11, height=6,bg="white")


# per capita

pc_prov_plot<-  
  ggplot(data = proj_data %>% filter(scenario%in% c(inventory,project_case) & prov !="Canada"))+
  geom_area(data=filter(proj_data,emissions>0 & scenario%in% c(inventory,project_case) & prov !="Canada" & year<=nir_year),
            aes(year,emissions/pop*10^6,fill=sector),color="black",position = "stack",size=0.5,alpha=.8)+
  facet_wrap( ~ prov,nrow = 1)+
  scale_x_continuous(breaks=pretty_breaks())+
  scale_fill_manual("",values = c(
    "Agriculture" = "#6AA84F",
    "Buildings" = "#C04B3F",
    "Electricity" = "#005CB9",
    "Heavy Industry" = "#A4A4A4",
    "Oil and Gas" = "grey20",
    "Transportation" = "orange",
    "Waste and Others" = "#9B8FB2"
  ))+
  scale_colour_manual("",values="black",guide = "legend")+
  guides(fill=guide_legend(nrow=1))+
  theme_irpp()+theme(axis.text.x = element_text(size = 12, colour = "black", angle = 90,hjust=1,vjust=0.5))+
  proj_labs(title=NULL,subtitle = NULL)+
  #theme(legend.position = c(.9,.8))+
  labs(caption=NULL)+
  NULL

pc_prov_plot+geom_area(data = proj_data %>% filter(scenario%in% c(inventory,project_case) & prov !="Canada" )%>%
                         filter((scenario==project_case & year>nir_year)|(scenario==inventory & year<=nir_year)),
                       aes(year,emissions/pop*10^6,fill=sector),color="black",position = "stack",size=0.1,alpha=.4)+
  geom_segment(data=inventory_totals %>% filter(year==nir_year),
               aes(x=nir_year,xend=nir_year,y=0,yend=per_cap,lty="Transition to projections"),linewidth = 1.5)+
  proj_labs(subtitle=paste(proj_subtitle," per capita (StatCan population estimates)", sep=""),
            title="Canadian GHG Emissions Per Capita by Province",
            NULL)+
  scale_linetype_manual("",values=c("21"))+
  labs(y=expression('Annual Emissions  '*'(tCO'[2]*'e per capita)'),title=NULL,subtitle=NULL)+
  NULL
#Figure 10
ggsave("images/inventory_proj_pc_larose.png",dpi = 300,width=14, height=7,bg="white")



#sector plots
prov_flag_palette <- c(
  BC   = "#FFCD00",  # golden yellow (flag sun)
  AB   = "#4F81BD",  # muted Alberta blue
  SK   = "#0D7338",  # olive green from SK flag
  MB   =  "#512D14",  # dusty red
  ON   = "#CF142B",  # deeper muted red
  QC   = "#002495",  # navy QC blue
  ATL  = "#C6543D",  # slate maritime blue
  TERR = "#555555"   # medium grey
)


sector_plot<-  
  ggplot()+
  geom_area(data=filter(proj_data,emissions>0 & scenario%in% c(inventory,project_case) & prov !="Canada" & year<=nir_year),
            aes(year,emissions,fill=prov),color="black",position = "stack",size=0.5,alpha=1)+
  facet_wrap( ~ sector,nrow = 1)+
  scale_x_continuous(breaks=pretty_breaks(n=5))+
  scale_fill_manual("",values=prov_flag_palette)+
  #scale_fill_gdocs("")+
  theme_irpp()+
  theme(axis.text.x = element_text(size = 12, colour = "black", angle = 90,hjust=1,vjust=0.5))+
  proj_labs(title=NULL,subtitle = NULL,caption = NULL)+
  scale_colour_manual("",values="black",guide = "legend")+
  scale_linetype_manual("",values="22")+
  guides(fill=guide_legend(nrow=1))+
  #theme(legend.position = c(.94,.75))+
  NULL

sector_proj<-
  sector_plot+geom_area(data = proj_data %>% filter(scenario%in% c(inventory,project_case) & prov !="Canada" )%>%
                          filter((scenario==project_case & year>nir_year)|(scenario==inventory & year<=nir_year)),
                        aes(year,emissions,fill=prov),color="black",position = "stack",size=0.1,alpha=.5)+
  geom_segment(data=sector_totals %>% filter(year==nir_year),
               aes(x=nir_year,xend=nir_year,y=0,yend=total_ghgs,lty="Transition to projections"))+
  #proj_labs(title = "Canadian GHG Emissions and Projections By Sector and Province")
  NULL
sector_proj
#Figure 9
ggsave("images/sector_proj_plain.png",dpi = 300,width=11, height=6,bg="white")


#emissions and targets graphs
  
  cdn_data<-proj_data_natl %>%
    filter(emissions>0)
  
#get 2016 reference case
  #https://data-donnees.az.ec.gc.ca/api/file?path=%2Fsubstances%2Fmonitor%2Fcanada-s-greenhouse-gas-emissions-projections%2FPrevious-Projections-Precedentes%2F2017%2FCanada-ghg-projections-scenarios.csv
  #file_loc<-"https://data-donnees.az.ec.gc.ca/api/file?path=%2Fsubstances%2Fmonitor%2Fcanada-s-greenhouse-gas-emissions-projections%2FPrevious-Projections-Precedentes%2F2017%2FCanada-ghg-projections-scenarios.csv"
  #download.file(file_loc,destfile="data/ec_projection_scenarios.csv",mode = "wb")
  
proj_2015<-read_csv("data/ec_projection_scenarios.csv",skip=2)%>%select(1,3)%>%clean_names()%>%
  rename("ref_case_2015"=2)%>%filter(!is.na(ref_case_2015),ref_case_2015!=0)%>%
  mutate(year=as.numeric(year))%>%filter(year>2014)
  

palette<-c(colors_tableau10()[1:4],"dodgerblue",colors_tableau10()[5:10])


targets<-data.frame(year=c(2020,2030,2050),target=732*c(1-.17,1-.30,0),projection=c(728,722,NA),bau=c(768,815,NA),adds=c(690,583,NA))
targets$year<-as.numeric(as.character(targets$year))
targets$sector<-"Total, Canada"



targets_graph<-
  ggplot()+
  geom_line(data=filter(cdn_data,scenario %in% c("NIR 2025")),aes(year,emissions),color="black",lty="solid",size=1.45)+
  geom_point(data=targets,aes(year,target),size=5,colour=palette[9])+
  geom_point(aes(2000,588.6),size=5,colour=palette[9])+ #rio target
  scale_color_manual("",values=palette[-1])+
  annotate("text",x=1990+(2019-1990)/2,y=790,label="National Inventory Emissions (1990-2023)",
           color="black",fontface="bold",hjust=0.5)+
  #Rio 
  annotate("text",x=2000,y=630,label="Rio Target\n(return to 1990 levels by 2000)",
           colour=palette[9],fontface="bold",hjust=0.5)+
  #kyoto
  #geom_point(aes(2010,565),size=5,colour=palette[9])+ #kyoto target
  geom_errorbarh(aes(xmin=2008,y=588.6*.94,xmax=2012),height=34,size=2,colour=palette[9])+
  annotate("text",x=2007,y=588.6*.94,label="Kyoto Target (6% below 1990 levels, 2008-12)",
           colour=palette[9],fontface="bold",hjust=1)+
  #copenhagen
  annotate("text",x=2013.8,y=732.218*.82,label="Copenhagen Target\n(17% below 2005 levels by 2020)",
           colour=palette[9],fontface="bold",vjust=0)+
  #paris
  annotate("text",x=2030,y=732.218*.7,label="Paris Target (30% below 2005 levels by 2030)",
           colour=palette[9],fontface="bold",hjust=1.05)+
  #glasgow
  #geom_point(aes(2030,423),size=5,colour=palette[9])+ #glasgow target
  geom_errorbar(aes(x=2030,ymax=732.218*.6,ymin=732.218*.55),width=1,size=2,colour=palette[9])+
  annotate("text",x=2029,y=732.218*.575,label="Glasgow Target (40-45% below 2005 levels by 2030)",
           colour=palette[9],fontface="bold",hjust=1)+
  #2025 NDC
  geom_errorbar(aes(x=2035,ymax=732.218*.55,ymin=732.218*.5),width=1,size=2,colour=palette[9])+
  annotate("text",x=2034,y=732.218*.525,label="2025 NDC Target (45-50% below 2005 levels by 2035)",
           colour=palette[9],fontface="bold",hjust=1)+
  
  #2050
  annotate("text",x=2049.5,y=-12,label="2050 Net Zero Goal",
           colour=palette[9],fontface="bold",hjust=1)+
  
  geom_hline(yintercept=0,size=1)+
  scale_y_continuous(expand = c(0,0),breaks=pretty_breaks(10))+expand_limits(y=c(0,850))+
  scale_x_continuous(limit=c(1990,2052),breaks=seq(1990,2055,10),expand = c(0,0))+
  tombe_theme()+theme(legend.position = "none")+
  
  labs(x="",y=expression('Annual Emissions '*'(MtCO'[2]*'e)'),
  )+
  coord_cartesian(clip = 'off')

targets_graph+ 
  geom_line(data=filter(cdn_data,scenario %in% c("2019 Reference Case")),aes(year,emissions),color=palette[7],lty="21",size=1.45)+
  annotate("text",x=2030.2,y=673,label="Fourth Biennial Report (2020) 2019 Reference Case",color=palette[7],fontface="bold",hjust=0,vjust=0.5)+
  
  geom_line(data=proj_2015,aes(year,ref_case_2015),color="grey30",lty="21",size=1.45)+
  annotate("text",x=2030.2,y=815,label="Second Biennial Report (2016) 2015 Reference Case",color="grey30",fontface="bold",hjust=0,vjust=0.5)+
  labs(#title="Canada's GHG Emissions, Projections and Future Targets",
    #subtitle="Source: Environment and Climate Change Canada National Emissions Inventory Report (2025) and Projections (2011-2024). Graph by Andrew Leach."
  )+
  
  geom_line(data=filter(cdn_data,scenario %in% c("NIR 2025","2025 With Measures Scenario"),
                        sector=="Total (excluding LULUCF accounting contribution)"
  ),aes(year,emissions),color="black",lty="11",size=1.45)+
  
  annotate("text",x=2035.2,y=606,label="2025 With Measures Scenario",color="black",fontface="bold",hjust=0)+
  
  geom_line(data=filter(cdn_data,scenario %in% c("NIR 2025","2025 With Measures Scenario"),
                        sector=="Total (including LULUCF accounting contribution)"
  ),aes(year,emissions),color="black",lty="21",size=1.45)+
  
  annotate("text",x=2035.2,y=576,label="2025 With Measures Scenario (incl. LULUCF)",color="black",fontface="bold",hjust=0)+
  
  
  
  geom_line(data=filter(cdn_data,scenario %in% c("2025 With Additional Measures Scenario"),
                        sector=="Total (excluding LULUCF accounting contribution, NBCS/Ag Measures, and WCI Credits)"
  ),aes(year,emissions),color="darkgreen",lty="11",size=1.45)+
  annotate("text",x=2035.2,y=554,label="2025 Additional Measures",color="darkgreen",fontface="bold",hjust=0,vjust=0.5)+
  
  geom_line(data=filter(cdn_data,scenario %in% c("2025 With Additional Measures Scenario"),
                        sector=="Total (including LULUCF accounting contribution and NBCS/Ag Measures, excluding WCI Credits)"
  ),aes(year,emissions),color="darkgreen",lty="21",size=1.45)+
  annotate("text",x=2035.2,y=513,label="2025 Additional Measures (incl. credits)",color="darkgreen",fontface="bold",hjust=0,vjust=0.5)+
  
  NULL
#figure 6
ggsave("images/emissions_and_targets_larose.png",bg="white",dpi=300,width=13,height=7)




#kaya Canada

download.file("https://ourworldindata.org/grapher/kaya-identity-co2.csv",destfile="kaya.csv",mode="wb")

kaya<-read_csv("kaya.csv")%>%clean_names()


label_to_plotmath <- function(x) {
  x |>
    str_replace_all("([Cc])o2", "CO[2]") |>   # Co2 → CO[2]
    str_replace_all(" ", "~")                # spaces → plotmath spacing
}




canada_kaya <- kaya %>% filter(entity=="Canada",year>=1990)%>%
  select(-entity,-code,-gdp_per_capita_annotations)%>% pivot_longer(-year)%>%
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
#figure 2
ggsave("images/kaya.png",width=12,height = 5,dpi=300)



# LFE plot

download.file("https://data-donnees.az.ec.gc.ca/api/file?path=%2Fsubstances%2Fmonitor%2Fgreenhouse-gas-reporting-program-ghgrp-facility-greenhouse-gas-ghg-data%2FPDGES-GHGRP-GHGEmissionsGES-2004-Present.xlsx",destfile = "fed_ghgs_new.xlsx",mode="wb")

plant_data <- read_excel("fed_ghgs_new.xlsx",sheet = "GHG Emissions GES 2004-2023")




names(plant_data) <- do.call(rbind,str_split(names(plant_data),"./."))[,1]
names(plant_data)[grepl("\\(",names(plant_data))& !grepl("\\)",names(plant_data))]<-
  paste(names(plant_data)[grepl("\\(",names(plant_data))& !grepl("\\)",names(plant_data))],")",sep="")
#plant_data <- read.xlsx(xlsxFile = "LFE-GHG-2004-Present.xlsx", sheet = 3, startRow = 1,skipEmptyRows = TRUE,detectDates = TRUE)

names(plant_data)[grepl("^Facility.NAICS.Code$",names(plant_data))]<-"NAICS"

plant_data<-plant_data%>%clean_names()%>%
  mutate(naics3=substr(naics,1,3),
         naics4=substr(naics,1,4),
         total_co2e=as.numeric(total_emissions_tonnes_co2e))%>%
  group_by(ghgrp_id_no)%>%
  fill(facility_province_or_territory)#fill missing prov



naics3_data <- read_excel("lfe_naics.xlsx", sheet = "NAICS3")%>%clean_names()
naics4_data <- read_excel("lfe_naics.xlsx", sheet = "NAICS4")%>%clean_names()




load("data/prov_ghgs.Rdata")
prov_ghgs$Sector<-NULL
prov_ghgs<-prov_ghgs %>% group_by(year) %>% mutate(GHGs=GHGs,national_ghgs=sum(GHGs))

plant_data<-merge(plant_data,naics3_data,by="naics3")
plant_data<-merge(plant_data,naics4_data,by="naics4")
naics3_data<-NULL
naics4_data<-NULL



#sector table

naics_freq<-plant_data %>% filter(reference_year==2023)%>%
  filter(total_co2e>=50000)%>%
  select(naics3_desc)%>%tabyl(naics3_desc)%>%
  arrange(-n)%>%mutate(total=cumsum(n))


prov_food_freq<-plant_data %>% filter(reference_year==2023)%>%
  filter(total_co2e>=50000)%>%
  filter(naics3_desc %in% c("Food Manufacturing","Beverage and Tobacco Product Manufacturing"))%>%
  select(facility_name,facility_location,facility_city_or_district_or_municipality,facility_province_or_territory,naics4_desc,total_emissions_tonnes_co2e)

prov_fert<-plant_data %>% filter(reference_year==2023)%>%
  #filter(total_co2e>=50000)%>%
  filter(naics2_desc %in% c("Agriculture"))%>%
  select(facility_name,facility_location,facility_city_or_district_or_municipality,facility_province_or_territory,naics4_desc,total_emissions_tonnes_co2e)



#         %>%tabyl(naics3_desc)%>%
#  arrange(-n)%>%mutate(total=cumsum(n))

sask_power<-plant_data %>% filter(reference_year==2023)%>%
  filter(grepl("Saskatchewan Power Corporation",reporting_company_legal_name))%>%
  select(facility_name,total_co2e)%>%
  arrange(-total_co2e)%>%mutate(total=cumsum(total_co2e))



plant_data<-plant_data %>% mutate(
  prov=as_factor(facility_province_or_territory),
  code=fct_recode(prov,"AB"="Alberta",
                  "BC"="British Columbia",
                  "NL"="Newfoundland and Labrador",
                  "MB"="Manitoba",
                  "SK"="Saskatchewan",
                  "NS"="Nova Scotia",
                  "ON"="Ontario",
                  "NT"="Northwest Territories",
                  "QC"="Quebec",
                  "NU"="Nunavut",
                  "NB"="New Brunswick",
                  "YT"="Yukon Territory",
                  "YT"="Yukon",
                  "PE"="Prince Edward Island",
                  #"NT & NU"="Northwest Territories and Nunavut",
                  #"NT & NU"="Northwest Territories including Nunavut"
  ),
)       

#NS_2017<-plant_data %>% filter(Code=="NS") %>% group_by(Reference.Year) %>% summarize(facilities=n(),ghgs=sum(as.numeric(`Total.Emissions.(tonnes.CO2e)`)))

plant_data$prov <- fct_collapse(plant_data$code,
                                "TERR" = c("NT", "NU","YT"),
                                "ATL" = c("NL", "NB","NS","PE"))

plant_data<-merge(plant_data,prov_ghgs,by.x=c("prov","reference_year"),by.y = c("prov","year"),all.x=TRUE)


#Cansim 17-10-0005-01
pop_data<-get_cansim("1710000501")%>% filter(Gender=="Total - gender",`Age group`=="All ages")%>%
  mutate(Prov=as.factor(GEO),
         Code=fct_recode(Prov,"AB"="Alberta",
                         "BC"="British Columbia",
                         "NL"="Newfoundland and Labrador",
                         "MB"="Manitoba",
                         "SK"="Saskatchewan",
                         "NS"="Nova Scotia",
                         "ON"="Ontario",
                         "NT"="Northwest Territories",
                         "QC"="Quebec",
                         "NU"="Nunavut",
                         "NB"="New Brunswick",
                         "YT"="Yukon",
                         "PE"="Prince Edward Island",
                         "NT & NU"="Northwest Territories and Nunavut",
                         "NT & NU"="Northwest Territories including Nunavut"),
         Prov_name=GEO,
         Prov_pop=VALUE,Year=REF_DATE,
         Code=fct_collapse(Code,
                           "TERR" = c("NT", "NU","YT","NT & NU"),
                           "ATL" = c("NL", "NB","NS","PE")))%>%
  select(Year,Prov_name,Code,Prov_pop)%>% group_by(Year,Code)%>%summarize(Prov_pop=sum(Prov_pop))%>%ungroup()

#prov_pop <- read.xlsx(xlsxFile = "LFE-GHG-2004-Present.xlsx", sheet = 8, startRow = 1,skipEmptyRows = TRUE,detectDates = TRUE)
#prov_pop<-melt(prov_pop,id=c("Prov_name","Code"), value.name = "Prov_Pop",variable.name = "Year")
#prov_pop$Prov_Pop<-as.numeric(prov_pop$Prov_Pop)
#save(prov_pop,file = "prov_pop.Rdata")

plant_data<-merge(plant_data,pop_data,by.x=c("prov","reference_year"),by.y = c("Code","Year"),all.x=TRUE)

plant_data<-plant_data%>%rename(ref_year=reference_year)



#making the full graph

#who are the lfe facilities?

plant_data<-plant_data %>%
  group_by(facility_name)%>%
  mutate(lfe_ind=(total_co2e>=10000)*1,
         lfe=sum(lfe_ind)>=1) %>%
  ungroup()%>%
  I()


df1 <- plant_data %>% 
  filter(lfe) %>% 
  group_by(prov,ref_year,naics2_desc) %>% 
  summarise(ghg=sum(total_co2e,na.rm = T),prov_ghgs=mean(GHGs),prov_pop=max(Prov_pop))%>% ungroup()%>%
  group_by(naics2_desc,ref_year) %>% mutate(sector_ghgs=sum(ghg/10^6),na.rm=T) %>% ungroup()%>%
  mutate(sector=as_factor(naics2_desc), sector=fct_reorder(sector,-sector_ghgs))%>%
  mutate(sector=fct_other(sector,keep = levels(sector)[1:5],  other_level = "Other")) %>%
  ungroup()%>% 
  group_by(prov,sector,ref_year) %>% 
  summarize(ghg=sum(ghg,na.rm=T)/10^6,
            prov_ghgs=unique(prov_ghgs),
            prov_pop=unique(prov_pop)) %>% ungroup()


#Keep top 6


df1 <- df1 %>% group_by(prov,ref_year) %>% 
  mutate(lfe_ghg=sum(ghg),other_ghg=prov_ghgs-lfe_ghg) %>% ungroup


df2<-df1 %>% pivot_wider(names_from=sector,values_from=ghg)
names(df2) <- sub("Other","Other Large Final Emitters", names(df2))
names(df2) <- sub("other_ghg","Small Emitters", names(df2))

#we get NA if there are no LFEs in a sector in a year - replace with zeros so area chart is smooth

df1<-df2 %>% pivot_longer(cols=-c("prov","ref_year","prov_ghgs","lfe_ghg","prov_pop"),values_to = "GHGs",names_to = "Sector") %>% 
  mutate(GHGs = replace_na(GHGs, 0))


df1$Sector<-fct_relevel(df1$Sector, "Other Large Final Emitters", after = Inf)
df1$Sector<-fct_relevel(df1$Sector, "Small Emitters", after = Inf)

my_palette<-c("#313695",brewer.pal(9, "Set1"))

lfe_proc<-df1
save(lfe_proc,file = "lfe_proc.Rdata")

load(file = "lfe_proc.Rdata")
df1<-lfe_proc
df1<-df1 %>% mutate(label=paste(ref_year," large emitter GHGs of ",round(lfe_ghg,0),"Mt, or ",round(lfe_ghg/prov_ghgs*100,0),"% of provincial emissions",sep=""))
df2<-df1 %>% group_by(ref_year,prov) %>% summarize(lfe_ghg=mean(lfe_ghg),prov_ghgs=mean(prov_ghgs)) %>% ungroup()%>%
  group_by(ref_year) %>% summarize(lfe_ghg=sum(lfe_ghg),prov_ghgs=sum(prov_ghgs)) %>% ungroup() 
natl_share<-last(df2$lfe_ghg)/last(df2$prov_ghgs)
natl_total<-last(df2$lfe_ghg)

df1<-df1 %>%
  mutate(prov=fct_relevel(prov,c("BC","AB",  "SK","MB", "ON","QC",   "ATL",  "TERR")))


ggplot(df1%>%
         mutate(Sector=fct_relevel(Sector,"Small Emitters",after=0),
                Sector=fct_relevel(Sector,"Oil and Gas",after=5)
         ))+
  geom_area(aes(ref_year,GHGs,fill=Sector),colour="black",position = "stack",size=.1)+
  #geom_line(aes(Ref_Year,`Provincial Emissions`),size=2)+
  facet_grid( ~ prov)+
  geom_label(data=df1 %>% filter(ref_year==2023,Sector=="Transportation"),
             aes(x=2004+(2023-2004)/2,
                 y=320,label=str_wrap(label, width = 20)),
             fontface = 'bold',
             size = 3,
             #box.padding = unit(0, "lines"),
             #point.padding = unit(0, "lines"),
             label.size=1,
             #segment.color = colors_ua10()[1],
             #segment.size = 0,
             #force = 10,ylim = 3000,
             #min.segment.length = unit(0.001, 'lines')
  )+
  scale_x_continuous(breaks=pretty_breaks(7),expand=c(0,0))+
  scale_y_continuous(breaks=pretty_breaks(),expand=c(0,0))+
  expand_limits(y=340)+
  scale_fill_manual(
    "",values = c(
      "Manufacturing" = "#0072B2",
      "Mining (except Oil and Gas)" = "#E69F00",
      "Oil and Gas" = "#D55E00",
      "Transportation" = "#CC79A7",
      "Utilities" = "#56B4E9",
      "Other Large Final Emitters" = "grey20",
      "Small Emitters" = "#999999"
    ),
    drop = FALSE
  )+
  guides(fill=guide_legend(nrow =1))+
  theme_irpp()+theme(axis.text.x = element_text(angle = 90,hjust=1,vjust=0.5))+
  labs(x=NULL,y=expression('Annual Emissions '*'(MtCO'[2]*'e)'),
       #title="2004-2023 Emissions from Large Emitters and the Rest of the Economy",
       #subtitle=paste("Large, point source emitters (facilities with annual emissions above 10kt/yr CO2e in any year) represented ",round(natl_total,0),"Mt (",round(natl_share*100,1),"%) of Canada's emissions in ",max(df1$ref_year),sep=""),
       #caption="Source: Environment Canada data, graph by @andrew_leach"
  )

#fig 12
ggsave("prov_ghgs_stack.png",bg="white",width=12,height=7.5,dpi=300)


#MAC:


# -----------------------------
# Example MAC curve data
# -----------------------------
mac <- tibble(
  option = paste0("Option ", 1:12),
  abatement = c(20, 15, 30, 10, 25, 18, 22, 16, 14, 12, 10, 8),   # tCO2
  cost = c(-120, -90, -60, -40, -20, 10, 25, 40, 60, 85, 110, 140) # €/tCO2
)

# Useful plot bounds
x_mid <- mean(range(mac$x_end))
y_max <- max(mac$cost)


# -----------------------------
# Prepare cumulative widths
# -----------------------------
mac <- mac %>%
  arrange(cost) %>%
  mutate(
    x_start = lag(cumsum(abatement), default = 0),
    x_end   = x_start + abatement,
    highlight = option == "Option 7"   # choose one block to emphasize
  )

# -----------------------------
# Plot MAC curve
# -----------------------------
ggplot(mac) +
  geom_rect(
    aes(
      xmin = x_start,
      xmax = x_end,
      ymin = 0,
      ymax = cost,
      fill = highlight
    ),
    color = "white",
    linewidth = 0.6
  ) +
  scale_x_continuous(expand=c(0,0))+
  scale_y_continuous(expand=c(0,0))+
  geom_hline(yintercept = 0, linewidth = 0.8) +
  scale_fill_manual(
    values = c(
      "TRUE"  = "#0B1F52",  # dark blue highlight
      "FALSE" = "#9CA3AF"   # muted grey-blue
    ),
    guide = "none"
  ) +
  labs(
    x=expression('Reduction in Emissions from Business-as-Usual '*'(tonnes CO'[2]*'e)'),
    y = "Marginal Abatement Cost ($/tonne)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10))
  )+
  # ---- Width annotation (abatement) ----
annotate(
  "segment",
  x = mac$x_start[mac$highlight],
  xend = mac$x_end[mac$highlight],
  y = -10, yend = -10,
  arrow = arrow(ends = "both", length = unit(0.15, "cm"))
) +
  annotate(
    "text",
    x = mean(c(mac$x_start[mac$highlight], mac$x_end[mac$highlight])),
    y = -25,
    label = "The width of the\nblock represents the\ntonnes of emissions reductions\nfrom deploying that solution",
    size = 4,
    vjust=1,
    hjust = 0.5
  ) +
  
  # ---- Height annotation (cost) ----
annotate(
  "segment",
  x = max(mac$x_end) + 5,
  xend = max(mac$x_end) + 5,
  y = 0,
  yend = y_max,
  arrow = arrow(ends = "both", length = unit(0.15, "cm"))
) +
  annotate(
    "text",
    x = max(mac$x_end) + 10,
    y = y_max / 2,
    label = "The height represents\n the cost per tonne\n reduced",
    size = 4,
    hjust = 0
  ) +
  
  # ---- Block meaning annotation ----
annotate(
  "curve",
  x = x_mid - 5, xend = mean(c(mac$x_start[mac$highlight], mac$x_end[mac$highlight])),
  y = y_max * 0.65, yend = mac$cost[mac$highlight],
  curvature = -0.3,
  arrow = arrow(length = unit(0.15, "cm"))
) +
  annotate(
    "text",
    x = x_mid - 20,
    y = y_max * 0.65,
    label = "Each block represents\n one potential\ndecarbonization option",
    size = 4,
    hjust = 0.5
  )+
  # ---- Block meaning annotation ----
annotate(
  "curve",
  x = x_mid - 15, xend = mean(c(mac$x_start[mac$highlight], mac$x_end[mac$highlight])),
  y = mac$cost[mac$highlight]+10, yend = mac$cost[mac$highlight],
  curvature = -0.3,
  arrow = arrow(length = unit(0.15, "cm"))
) +
  annotate(
    "text",
    x = x_mid - 40,
    y = mac$cost[mac$highlight],
    label = "Area of the block\n is the total cost of\n the decarbonization option",
    size = 4,
    hjust = 0.5
  )+
  
  expand_limits(x=235)+
  theme(plot.margin = margin(l=5,t=5,b=5,r=80))+
  coord_cartesian(clip = "off") 

#figure 3 sketch

