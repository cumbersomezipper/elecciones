####Carga de paquetes####
library (did)
library (plyr)
library (dplyr)
library (ggplot2)
library (lfe)
library (ggthemes)
library (PanelMatch)
library (readstata13)
library (readxl)
library (stargazer)
library (Synth)
library (tidyverse)
library (tidyr)
library (viridis)
library (did)
library (PanelMatch)
library (sf)
library (geosphere)
library (rddensity)
library (rdrobust)
library (grid)
library (Rmisc)
library (ggrepel)
library(extrafont)
library(kit)
loadfonts(device = "win", quiet = TRUE) 

####setwd####
setwd("C:/Users/Usuario/OneDrive/ITAM/OneDrive - INSTITUTO TECNOLOGICO AUTONOMO DE MEXICO/Data")

####Tema####
theme_personal<-function (){
  font<-"Times New Roman"
  theme_map () %+replace%
    theme(
      plot.title = element_text (
        family=font,
        size=22,
        face="bold",
        hjust=0.5
      ),
      plot.subtitle = element_text (
        family=font,
        face="italic",
        size=20,
        hjust=0.5
      ),
      plot.caption = element_text (
        family=font,
        face="italic",
        size=14,
        hjust=1
      ),
      plot.background = element_rect (
        color="black",
        size=2
      ),
      legend.title= element_text (
        family=font,
        size=13
      ),
      legend.text = element_text (
        family=font,
        size=11
      ),
      legend.background = element_rect(
        fill=NULL,
        size=1,
        linetype = "solid",
        color="black"
      )
    )
}
####Carga y manipulacion de mapas####
mex_mun <-st_read("Mapas/Mexico municipalities/Mexico_municipalities.shp")
summary (mex_mun)

mex_sec <-st_read ("Mapas/SECCION/SECCION.shp")
sort((unique(mex_sec$entidad)))

mex_est<-st_read("Mapas/Mexico states/Mexico_States.shp")
summary(mex_est)
sort(unique(mex_est$NAME))
mex_est<-mex_est %>%
  mutate (
    NAME = recode (NAME,"Distrito Federal"="Ciudad de México"),
    CIRCUNSCRIPCION=ifelse(NAME %in% c("Baja California","Baja California Sur","Chihuahua","Durango","Jalisco","Nayarit","Sinaloa","Sonora"),1,
                           ifelse(NAME %in% c("Aguascalientes","Coahuila","Guanajuato","Nuevo León","Querétaro","San Luis Potosí","Tamaulipas","Zacatecas"),2,
                                  ifelse (NAME %in% c("Campeche","Chiapas","Oaxaca","Quintana Roo","Tabasco","Veracruz","Yucatán"),3,
                                          ifelse (NAME %in% c("Ciudad de México","Guerrero","Morelos","Puebla","Tlaxcala"),4,5))))
  )
mex_cir <- mex_est %>% group_by (CIRCUNSCRIPCION) %>% summarise (
  geometry = st_union (geometry))
summary(mex_cir)

mex_dif<-st_read("Mapas/Distritos federales/DISTRITO_FEDERAL.shp")

mex_manzana<-st_read ("Mapas/MANZANAS/MANZANAS.shp")
summary(mex_manzana)
cdm_manzana<-filter(mex_manzana,entidad==9)
summary(cdm_manzana)
ggplot (cdm_manzana) +
  geom_sf ()+
  theme_personal ()
bju_manzana<-filter(cdm_manzana,distrito==15)
ggplot (bju_manzana) +
  geom_sf ()+
  theme_personal ()
view (bju_manzana)

tab_manzana<-filter(mex_manzana, entidad==27)
view(tab_manzana)
ggplot (tab_manzana) +
  geom_sf ()+
  theme_personal ()

vsa_manzana<-filter(tab_manzana, municipio==4, localidad==1)
view(vsa_manzana)
ggplot (vsa_manzana) +
  geom_sf (aes (fill=factor(manzana)))+
  theme_personal ()

####Carga y manipulacion de resultados electorales####
mexico_dip_2015<-read.csv("Elecciones/2015/diputados.csv")
head(mexico_dip_2015)
summary(mexico_dip_2015)

mexico_dip_2018<-read.csv("Elecciones/2018/DIPUTACIONES_MR_csv/2018_SEE_DIP_FED_MR_NAL_CAS.csv")
head(mexico_dip_2018)
summary (mexico_dip_2018)
mexico_dip_2018<-mexico_dip_2018 %>%
  rename(
    PES=ES
  ) %>%
  mutate (
    PARTICIPACION=ifelse(LISTA_NOMINAL>0, TOTAL_VOTOS/LISTA_NOMINAL,NA)
  ) 
view(filter(mexico_dip_2018, PARTICIPACION>1))
#####2021####
#####Computo por casilla####
mexico_dip_2021<-read.csv("Elecciones/2021/MR/diputaciones.csv")
head(mexico_dip_2021)
summary (mexico_dip_2021)
colnames(mexico_dip_2021)
sort(unique(mexico_dip_2021$ID_ESTADO))
sort(unique(mexico_dip_2021$NOMBRE_ESTADO))
nrow(mexico_dip_2021)
vxm<-data.frame(
NOMBRE_ESTADO=c("AGUASCALIENTES",#
                "BAJA CALIFORNIA","BAJA CALIFORNIA","BAJA CALIFORNIA","BAJA CALIFORNIA","BAJA CALIFORNIA","BAJA CALIFORNIA","BAJA CALIFORNIA",#
                "BAJA CALIFORNIA SUR","BAJA CALIFORNIA SUR",#
                "CAMPECHE","CAMPECHE",#
                "COLIMA","COLIMA",#
                "CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS","CHIAPAS",
                "CHIHUAHUA","CHIHUAHUA","CHIHUAHUA","CHIHUAHUA","CHIHUAHUA","CHIHUAHUA","CHIHUAHUA",#
                "CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO",
                "CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO","CIUDAD DE MÉXICO",
                "DURANGO","DURANGO","DURANGO","DURANGO",#DGO
                "GUANAJUATO",#GTO
                "GUERRERO","GUERRERO","GUERRERO","GUERRERO","GUERRERO","GUERRERO","GUERRERO","GUERRERO",#GRO #71
                "HIDALGO","HIDALGO","HIDALGO","HIDALGO","HIDALGO","HIDALGO","HIDALGO",#HGO
                "JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO","JALISCO",#JAL
                "MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO","MÉXICO",
                "MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN","MICHOACÁN",#MIC
                "NAYARIT","NAYARIT","NAYARIT",#NAY
                "OAXACA","OAXACA","OAXACA","OAXACA","OAXACA","OAXACA","OAXACA","OAXACA","OAXACA","OAXACA",#OAX
                "PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA","PUEBLA",#PUE
                "QUINTANA ROO","QUINTANA ROO","QUINTANA ROO","QUINTANA ROO",#QOO
                "SAN LUIS POTOSÍ","SAN LUIS POTOSÍ","SAN LUIS POTOSÍ","SAN LUIS POTOSÍ","SAN LUIS POTOSÍ","SAN LUIS POTOSÍ","SAN LUIS POTOSÍ",#SLP
                "SINALOA","SINALOA","SINALOA","SINALOA","SINALOA","SINALOA","SINALOA",#SIN
                "SONORA","SONORA","SONORA","SONORA","SONORA","SONORA","SONORA",#SON
                "TABASCO","TABASCO","TABASCO","TABASCO","TABASCO","TABASCO",#TAB
                "TLAXCALA","TLAXCALA","TLAXCALA",#TLX
                "VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ","VERACRUZ",
                "ZACATECAS","ZACATECAS","ZACATECAS","ZACATECAS"),
ID_DISTRITO=c(1,#AGS
              1,3,4,5,6,7,8,#BCN
              1,2,#BCS
              1,2,#CAM
              1,2,#COL
              1,2,3,4,5,6,7,8,9,10,11,12,13,#CHS
              1,2,3,4,5,7,9,#CHI
              1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,#CDM
              1,2,3,4,#DUR
              8,#GTO
              1,3,4,5,6,7,8,9,#GRO #71
              1,2,3,4,5,6,7,#HGO
              1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,#JAL
              1,2,3,6,7,9,14,15,19,20,24,26,27,29,31,32,33,34,35,36,39,40,41,#MEX #121
              1,2,3,4,5,6,7,8,9,10,11,12,#MIC
              1,2,3,#NAY
              1,2,3,4,5,6,7,8,9,10,#OAX
              1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,#PUE
              1,2,3,4,#QOO
              1,2,3,4,5,6,7,#SLP
              1,2,3,4,5,6,7,#SIN
              1,2,3,4,5,6,7,#SON
              1,2,3,4,5,6,#TAB
              1,2,3,#TLX
              1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,
              1,2,3,4),
 PARTIDO=c("PAN",#AGS
           "PAN","PRI","PRI","PAN","PRD","PRI","PRD",#BCN
           "PAN","PRD",#BCS
           "PRI","PAN",#CAM
           "PAN","PRI",#COL
           "PRD","PRI","PRD","PAN","PRI","PRD","PAN","PRI","PAN","PRI","PRD","PRI","PRD",#CHS
           "PRD","PRD","PRD","PAN","PAN","PAN","PAN",#CHI
           "PRD","PRI","PAN","PRD","PRI","PAN","PRD","PRI","PRD","PAN","PRD","PRD","PRD","PRD","PAN","PRI","PAN","PRD","PRI","PRD","PRI","PRI","PAN","PAN",
           "PAN","PRI","PRD","PAN",#DUR
           "PAN",#GTO
           "PRI","PRD","PRD","PRD","PRD","PRI","PRI","PRI",#GRO #71
           "PRI","PAN","PRD","PAN","PRD","PRI","PRI",#HGO
           "PAN","PAN","PAN","PRI","PRD","PAN","PRI","PAN","PRD","PAN","PRI","PRD","PAN","PRD","PAN","PRD","PRI","PRI","PRD","PRI",#JAL
           "PRI","PRD","PRI","PRD","PAN","PRI","PAN","PAN","PAN","PRD","PAN","PRI","PRI","PRD","PRD","PRD","PRI","PAN","PRI","PRI","PRI","PAN","PRI",#MEX
           "PRI","PRD","PRD","PAN","PAN","PAN","PRI","PRI","PRD","PAN","PRD","PRI",#MIC
           "PRI","PRD","PAN",#NAY
           "PRD","PRD","PRI","PAN","PRI","PRD","PRI","PRI","PRI","PAN",#OAX
           "PRD","PRI","PRI","PRD","PRD","PRI","PAN","PRI","PAN","PAN","PAN","PAN","PRD","PRI","PRI",#PUE
           "PAN","PRI","PRD","PRD",#QOO
           "PRI","PRD","PRI","PRD","PAN","PAN","PAN",#SLP
           "PAN","PAN","PRI","PRI","PRI","PRD","PRI",#SIN
           "PAN","PAN","PAN","PRD","PRI","PRI","PRI",#SON
           "PRI","PRD","PRD","PRD","PRD","PAN",#TAB
           "PAN","PRD","PRI",#TLX
           "PAN","PAN","PAN","PAN","PRD","PRD","PAN","PRI","PRI","PRI","PRI","PAN","PAN","PRD","PRI","PRI","PAN","PRD","PRD","PRD",
           "PRI","PAN","PRI","PRD"))
summary (vxm)

vxm<-vxm %>%
  mutate (
    CIRCUNSCRIPCION=ifelse(NOMBRE_ESTADO %in% c("BAJA CALIFORNIA","BAJA CALIFORNIA SUR","CHIHUAHUA","DURANGO","JALISCO","NAYARIT","SINALOA","SONORA"),1,
                           ifelse(NOMBRE_ESTADO %in% c("AGUASCALIENTES","COAHUILA","GUANAJUATO","NUEVO LEÓN","QUERÉTARO","SAN LUIS POTOSÍ","TAMAULIPAS","ZACATECAS"),2,
                                  ifelse (NOMBRE_ESTADO %in% c("CAMPECHE","CHIAPAS","OAXACA","QUINTANA ROO","TABASCO","VERACRUZ","YUCATAN"),3,
                                          ifelse (NOMBRE_ESTADO %in% c("CIUDAD DE MÉXICO","GUERRERO","MORELOS","PUEBLA","TLAXCALA"),4,5))))
  ) %>%
  relocate(CIRCUNSCRIPCION,.before=NOMBRE_ESTADO) %>%
  mutate(
    vxmPAN=ifelse(PARTIDO=="PAN",1,0),
    vxmPRI=ifelse(PARTIDO=="PRI",1,0),
    vxmPRD=ifelse(PARTIDO=="PRD",1,0),
  )
summary (vxm)
write.csv(vxm,"C:/Users/Usuario/OneDrive/ITAM/OneDrive - INSTITUTO TECNOLOGICO AUTONOMO DE MEXICO/Data/Elecciones/2021/MR/vapormexico.csv", row.names = FALSE)
jhh<-read.csv("Elecciones/2021/MR/juntoshacemoshistoria.csv")
summary(jhh)


ifelse(
  PVEM_PT_MORENA%%3==2,
  ifelse(
    PVEM>PT & PVEM>MORENA,
    PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,ifelse (
      PVEM==PT & PVEM>MORENA,
      PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
      ifelse (
        PVEM>PT & PVEM==MORENA,
        PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
        PVEM_PT_MORENA%/%3
      )
    )
  ),
  ifelse(
    PVEM_PT_MORENA%%3==1,
    ifelse (
      PVEM>=PT & PVEM>=MORENA,
      PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,
      PVEM_PT_MORENA%/%3
      ),
    PVEM_PT_MORENA%/%3
    )
  )
ifelse(
  PVEM>PT & PVEM>MORENA,
  "Le tocan 2",ifelse (
    PVEM==PT & PVEM>MORENA,
    "Le toca 1",
    ifelse (
      PVEM>PT & PVEM==MORENA,
      "Le toca 1",
      "Le toca 0"
      )
    )
  )
ifelse(
  PVEM_PT_MORENA%%3==1,
  ifelse (
    PVEM>=PT & PVEM>=MORENA,
    "Le toca 1",
    "Le toca 0"
    ),
  "Le toca 0"
  )


mexico_dip_2021 <-mexico_dip_2021 %>%
  rename (
    PAN_PRI_PRD=PAN.PRI.PRD,
    PAN_PRI=PAN.PRI,
    PAN_PRD=PAN.PRD,
    PRI_PRD=PRI.PRD,
    PVEM_PT_MORENA=PVEM.PT.MORENA,
    PVEM_PT=PVEM.PT,
    PVEM_MORENA=PVEM.MORENA,
    PT_MORENA=PT.MORENA,
    NO_REGISTRADOS=CANDIDATO.A.NO.REGISTRADO.A,
    NULOS=VOTOS.NULOS,
    TOTAL_VOTOS=TOTAL_VOTOS_CALCULADOS,
    LISTA_NOMINAL=LISTA_NOMINAL_CASILLA
  ) %>%
  mutate (
    CLAVE_CASILLA=NULL,
    CLAVE_ACTA=NULL,
    NUM_ACTA_IMPRESO=NULL,
    OBSERVACIONES=NULL,
    MECANISMOS_TRASLADO=NULL,
    FECHA_HORA=NULL,
    CIRCUNSCRIPCION=ifelse(NOMBRE_ESTADO %in% c("BAJA CALIFORNIA","BAJA CALIFORNIA SUR","CHIHUAHUA","DURANGO","JALISCO","NAYARIT","SINALOA","SONORA"),1,
                           ifelse(NOMBRE_ESTADO %in% c("AGUASCALIENTES","COAHUILA","GUANAJUATO","NUEVO LEÓN","QUERÉTARO","SAN LUIS POTOSÍ","TAMAULIPAS","ZACATECAS"),2,
                                  ifelse (NOMBRE_ESTADO %in% c("CAMPECHE","CHIAPAS","OAXACA","QUINTANA ROO","TABASCO","VERACRUZ","YUCATAN"),3,
                                          ifelse (NOMBRE_ESTADO %in% c("CIUDAD DE MÉXICO","GUERRERO","MORELOS","PUEBLA","TLAXCALA"),4,5)))),
    PARTICIPACION=ifelse(LISTA_NOMINAL>0, (TOTAL_VOTOS/LISTA_NOMINAL)*100,NA),
    subtotalMORENA_1=ifelse(
      PVEM_PT_MORENA%%3==2,
      ifelse(
        MORENA>PVEM & MORENA>PT,
        PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,ifelse (
          MORENA==PVEM & MORENA>PT,
          PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
          ifelse (
            MORENA>PVEM & MORENA==PT,
            PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
            PVEM_PT_MORENA%/%3
          )
        )
      ),
      ifelse(
        PVEM_PT_MORENA%%3==1,
        ifelse (
          MORENA>PT & MORENA>PT,
          PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,
          PVEM_PT_MORENA%/%3
        ),
        PVEM_PT_MORENA%/%3
      )
    ),
    subtotalMORENA_2=ifelse(MORENA>PVEM,PVEM_MORENA%/%2+PVEM_MORENA%%2,PVEM_MORENA%/%2),
    subtotalMORENA_3=ifelse(MORENA>PT,PT_MORENA%/%2+PT_MORENA%%2,PT_MORENA%/%2),
    subtotalPVEM_1=ifelse(
      PVEM_PT_MORENA%%3==2,
      ifelse(
        PVEM>=PT & PVEM>=MORENA,
        PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,ifelse (
          PVEM==PT & PVEM>MORENA,
          PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
          ifelse (
            PVEM>PT & PVEM==MORENA,
            PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
            PVEM_PT_MORENA%/%3
          )
        )
      ),
      ifelse(
        PVEM_PT_MORENA%%3==1,
        ifelse (
          PVEM>=PT & PVEM>=MORENA,
          PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,
          PVEM_PT_MORENA%/%3
        ),
        PVEM_PT_MORENA%/%3
      )
    ),
    subtotalPVEM_2=ifelse(PVEM>=MORENA,PVEM_MORENA%/%2+PVEM_MORENA%%2,PVEM_MORENA%/%2),
    subtotalPVEM_3=ifelse(PVEM>=PT,PVEM_PT%/%2+PVEM_PT%%2,PVEM_PT%/%2),
    subtotalPT_1=ifelse(
      PVEM_PT_MORENA%%3==2,
      ifelse(
        PT>PVEM & PT>=MORENA,
        PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,ifelse (
          PT==PVEM & PT>MORENA,
          PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
          ifelse (
            PT>PVEM & PT==MORENA,
            PVEM_PT_MORENA%/%3+(PVEM_PT_MORENA%%3)/2,
            PVEM_PT_MORENA%/%3
          )
        )
      ),
      ifelse(
        PVEM_PT_MORENA%%3==1,
        ifelse (
          PT>PVEM & PT>=MORENA,
          PVEM_PT_MORENA%/%3+PVEM_PT_MORENA%%3,
          PVEM_PT_MORENA%/%3
        ),
        PVEM_PT_MORENA%/%3
      )
    ),
    subtotalPT_2=ifelse(PT>=MORENA,PT_MORENA%/%2+PT_MORENA%%2,PT_MORENA%/%2),
    subtotalPT_3=ifelse(PT>PVEM,PVEM_PT%/%2+PVEM_PT%%2,PVEM_PT%/%2),
    subtotalPAN_1=ifelse(
      PAN_PRI_PRD%%3==2,
      ifelse(
        PAN>=PRI & PAN>=PRD,
        PAN_PRI_PRD%/%3+PAN_PRI_PRD%%3,ifelse (
          PAN==PRI & PAN>PRD,
          PAN_PRI_PRD%/%3+(PAN_PRI_PRD%%3)/2,
          ifelse (
            PAN>PRI & PAN==PRD,
            PAN_PRI_PRD%/%3+(PAN_PRI_PRD%%3)/2,
            PAN_PRI_PRD%/%3
          )
        )
      ),
      ifelse(
        PAN_PRI_PRD%%3==1,
        ifelse (
          PAN>=PRI & PAN>=PRD,
          PAN_PRI_PRD%/%3+PAN_PRI_PRD%%3,
          PAN_PRI_PRD%/%3
        ),
        PAN_PRI_PRD%/%3
      )
    ),
    subtotalPAN_2=ifelse(PAN>=PRI,PAN_PRI%/%2+PAN_PRI%%2,PAN_PRI%/%2),
    subtotalPAN_3=ifelse(PAN>=PRD,PAN_PRD%/%2+PAN_PRD%%2,PAN_PRD%/%2),
    subtotalPRI_1=ifelse(
      PAN_PRI_PRD%%3==2,
      ifelse(
        PRI>PAN & PRI>=PRD,
        PAN_PRI_PRD%/%3+PAN_PRI_PRD%%3,ifelse (
          PRI==PAN & PRI>PRD,
          PAN_PRI_PRD%/%3+(PAN_PRI_PRD%%3)/2,
          ifelse (
            PRI>PAN & PAN==PRD,
            PAN_PRI_PRD%/%3+(PAN_PRI_PRD%%3)/2,
            PAN_PRI_PRD%/%3
          )
        )
      ),
      ifelse(
        PAN_PRI_PRD%%3==1,
        ifelse (
          PRI>PAN & PRI>=PRD,
          PAN_PRI_PRD%/%3+PAN_PRI_PRD%%3,
          PAN_PRI_PRD%/%3
        ),
        PAN_PRI_PRD%/%3
      )
    ),
    subtotalPRI_2=ifelse(PRI>PAN,PAN_PRI%/%2+PAN_PRI%%2,PAN_PRI%/%2),
    subtotalPRI_3=ifelse(PRI>=PRD,PRI_PRD%/%2+PRI_PRD%%2,PRI_PRD%/%2),
    subtotalPRD_1=ifelse(
      PAN_PRI_PRD%%3==2,
      ifelse(
        PRD>PAN & PRD>PRI,
        PAN_PRI_PRD%/%3+PAN_PRI_PRD%%3,
        ifelse (
          PRD==PAN & PRD>PRI,
          PAN_PRI_PRD%/%3+(PAN_PRI_PRD%%3)/2,
          ifelse (
            PAN>PRI & PAN==PRD,
            PAN_PRI_PRD%/%3+(PAN_PRI_PRD%%3)/2,
            PAN_PRI_PRD%/%3
          )
        )
      ),
      ifelse(
        PAN_PRI_PRD%%3==1,
        ifelse (
          PRD>PAN & PRD>PRI,
          PAN_PRI_PRD%/%3+PAN_PRI_PRD%%3,
          PAN_PRI_PRD%/%3
        ),
        PAN_PRI_PRD%/%3
      )
    ),
    subtotalPRD_2=ifelse(PRD>PAN,PAN_PRD%/%2+PAN_PRD%%2,PAN_PRD%/%2),
    subtotalPRD_3=ifelse(PRD>PRI,PRI_PRD%/%2+PRI_PRD%%2,PRI_PRD%/%2),
    totalPAN=PAN+subtotalPAN_1+subtotalPAN_2+subtotalPAN_3,
    totalPRI=PRI+subtotalPRI_1+subtotalPRI_2+subtotalPRI_3,
    totalPRD=PRD+subtotalPRD_1+subtotalPRD_2+subtotalPRD_3,
    totalPVEM=PVEM+subtotalPVEM_1+subtotalPVEM_2+subtotalPVEM_3,
    totalPT=PT+subtotalPT_1+subtotalPT_2+subtotalPT_3,
    totalMORENA=MORENA+subtotalMORENA_1+subtotalMORENA_2+subtotalMORENA_3,
    total_1=PAN+PRI+PRD+PVEM+PT+MC+MORENA+PES+RSP+FXM+CI+PAN_PRI_PRD+PAN_PRI+PAN_PRD+PRI_PRD+PVEM_PT_MORENA+PVEM_PT+PVEM_MORENA+PT_MORENA,
    total_2=totalPAN+totalPRI+totalPRD+totalPVEM+totalPT+totalMORENA+MC+PES+RSP+FXM+CI,
    distance=total_1-total_2
      )
summary(mexico_dip_2021)
view(filter(mexico_dip_2021,distance!=0))

mexico_dip_2021_sec_coa<-aggregate(cbind(PAN,PRI,PRD,PVEM,PT,MC,MORENA,PES,RSP,FXM,CI,PAN_PRI_PRD,PAN_PRI,PAN_PRD,PRI_PRD,PVEM_PT_MORENA,PVEM_PT,PVEM_MORENA,PT_MORENA,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION+ID_ESTADO+NOMBRE_ESTADO+ID_DISTRITO+NOMBRE_DISTRITO+SECCION+CASILLA, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_sec_coa<-mexico_dip_2021_sec_coa[order(mexico_dip_2021_sec_coa$ID_ESTADO,mexico_dip_2021_sec_coa$ID_DISTRITO,mexico_dip_2021_sec_coa$SECCION),] 
mexico_dip_2021_sec_coa<-mexico_dip_2021_sec_coa %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100)
head (mexico_dip_2021_sec_coa)
summary (mexico_dip_2021_sec_coa)

mexico_dip_2021_sec_par<-aggregate(cbind(totalPAN,totalPRI,totalPRD,totalPVEM,totalPT,MC,totalMORENA,PES,RSP,FXM,CI,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION+ID_ESTADO+NOMBRE_ESTADO+ID_DISTRITO+NOMBRE_DISTRITO+SECCION+CASILLA, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_sec_par<-mexico_dip_2021_sec_par[order(mexico_dip_2021_sec_par$ID_ESTADO,mexico_dip_2021_sec_par$ID_DISTRITO,mexico_dip_2021_sec_par$SECCION),] 
mexico_dip_2021_sec_par<-mexico_dip_2021_sec_par %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100)
head (mexico_dip_2021_sec_par)
summary (mexico_dip_2021_sec_par)

mexico_dip_2021_dis_coa<-aggregate(cbind(PAN,PRI,PRD,PVEM,PT,MC,MORENA,PES,RSP,FXM,CI,PAN_PRI_PRD,PAN_PRI,PAN_PRD,PRI_PRD,PVEM_PT_MORENA,PVEM_PT,PVEM_MORENA,PT_MORENA,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION+ID_ESTADO+NOMBRE_ESTADO+ID_DISTRITO+NOMBRE_DISTRITO, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_dis_coa<-mexico_dip_2021_dis_coa[order(mexico_dip_2021_dis_coa$ID_ESTADO,mexico_dip_2021_dis_coa$ID_DISTRITO),] 
mexico_dip_2021_dis_coa<-mexico_dip_2021_dis_coa %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100)
head (mexico_dip_2021_dis_coa)
summary (mexico_dip_2021_dis_coa)

mexico_dip_2021_dis_par<-aggregate(cbind(totalPAN,totalPRI,totalPRD,totalPVEM,totalPT,MC,totalMORENA,PES,RSP,FXM,CI,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION+ID_ESTADO+NOMBRE_ESTADO+ID_DISTRITO+NOMBRE_DISTRITO, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_dis_par<-mexico_dip_2021_dis_par[order(mexico_dip_2021_dis_par$ID_ESTADO,mexico_dip_2021_dis_par$ID_DISTRITO),] 
mexico_dip_2021_dis_par<-mexico_dip_2021_dis_par %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100)
head (mexico_dip_2021_dis_par)
summary (mexico_dip_2021_dis_par)

mexico_dip_2021_est_coa<-aggregate(cbind(PAN,PRI,PRD,PVEM,PT,MC,MORENA,PES,RSP,FXM,CI,PAN_PRI_PRD,PAN_PRI,PAN_PRD,PRI_PRD,PVEM_PT_MORENA,PVEM_PT,PVEM_MORENA,PT_MORENA,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION+ID_ESTADO+NOMBRE_ESTADO, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_est_coa<-mexico_dip_2021_est_coa[order(mexico_dip_2021_est_coa$ID_ESTADO),] 
mexico_dip_2021_est_coa<-mexico_dip_2021_est_coa %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100)
head (mexico_dip_2021_est_coa)
summary (mexico_dip_2021_est_coa)

mexico_dip_2021_est_par<-aggregate(cbind(totalPAN,totalPRI,totalPRD,totalPVEM,totalPT,MC,totalMORENA,PES,RSP,FXM,CI,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION+ID_ESTADO+NOMBRE_ESTADO, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_est_par<-mexico_dip_2021_est_par[order(mexico_dip_2021_est_par$ID_ESTADO),] 
mexico_dip_2021_est_par<-mexico_dip_2021_est_par %>%
  mutate (
    shPAN=(totalPAN/TOTAL_VOTOS)*100,
    shPRI=(totalPRI/TOTAL_VOTOS)*100,
    shPRD=(totalPRD/TOTAL_VOTOS)*100,
    shPVEM=(totalPVEM/TOTAL_VOTOS)*100,
    shPT=(totalPT/TOTAL_VOTOS)*100,
    shMC=(MC/TOTAL_VOTOS)*100,
    shMORENA=(totalMORENA/TOTAL_VOTOS)*100,
    shOTROS=((PES+RSP+FXM+CI)/TOTAL_VOTOS)*100,
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100,
    ganador=ifelse(totalPAN>totalPRI & totalPAN>totalMORENA & totalPAN>MC & totalPAN>totalPVEM,"PAN",
                   ifelse(totalPRI>totalMORENA & totalPRI>MC & totalPAN>totalPVEM,"PRI",
                          ifelse(totalMORENA>MC & totalMORENA>totalPVEM,"MORENA",
                                 ifelse(MC>totalPVEM,"MC","PVEM")))),
    CODE=c("MX01","MX02","MX03","MX04","MX07","MX08","MX05","MX06","MX09","MX10","MX11","MX12",
           "MX13","MX14","MX15","MX16","MX17","MX18","MX19","MX20","MX21","MX22","MX23","MX24",
           "MX25","MX26","MX27","MX28","MX29","MX30","MX31","MX32")
    )
head (mexico_dip_2021_est_par)
summary(mex_est)
head(mex_est)
sort(unique(mex_est$NAME))
mexico_dip_2021_est_par<-left_join(mexico_dip_2021_est_par,mex_est,by="CODE")
mexico_dip_2021_est_par$ganador <- factor(mexico_dip_2021_est_par$ganador, levels = c("MORENA", "PAN", "PRI","PVEM","MC"))
ggplot(mexico_dip_2021_est_par)+
  geom_sf(aes(geometry=geometry,fill=ganador), color="white", size = 1.2)+
  theme_personal ()+
  scale_fill_manual(values=c("#7b1827","#0055b8","#00923f","#50b747", "#f78f1e")) +
  labs(title = "Partido ganador-por entidad federativa",
       subtitle="Elección federal de 2021",
       fill="Partido",
       caption="Con base en los datos de los cómputo distritales del INE\nRealización propia")
ggsave(
  "mexico_dip_2021_est_par.png",
  plot=last_plot(),
  width = 29.7, height = 21, units = "cm",
  dpi=320)

mexico_dip_2021_est_ofo<-aggregate(cbind(totalPAN,totalPRI,totalPRD,totalPVEM,totalPT,MC,totalMORENA,PES,RSP,FXM,CI,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION+ID_ESTADO+NOMBRE_ESTADO, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_est_ofo<-mexico_dip_2021_est_ofo[order(mexico_dip_2021_est_ofo$ID_ESTADO),] 
mexico_dip_2021_est_ofo<-mexico_dip_2021_est_ofo %>%
  mutate (
    Oficialismo=totalPVEM+totalPT+totalMORENA,
    Oposicion=totalPAN+totalPRI+totalPRD+MC,
    Otros=PES+RSP+FXM+CI,
    shOficialismo=(Oficialismo/TOTAL_VOTOS)*100,
    shOposicion=(Oposicion/TOTAL_VOTOS)*100,
    shOtros=(Otros/TOTAL_VOTOS)*100,
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100,
    ganador=ifelse(Oficialismo>Oposicion,"Morena y aliados (PVEM, PT)","Oposicion (PAN, PRI, PRD, MC)"),
    CODE=c("MX01","MX02","MX03","MX04","MX07","MX08","MX05","MX06","MX09","MX10","MX11","MX12",
           "MX13","MX14","MX15","MX16","MX17","MX18","MX19","MX20","MX21","MX22","MX23","MX24",
           "MX25","MX26","MX27","MX28","MX29","MX30","MX31","MX32")
  )
head (mexico_dip_2021_est_ofo)
summary(mex_est)
head(mex_est)
sort(unique(mex_est$NAME))
mexico_dip_2021_est_ofo<-left_join(mexico_dip_2021_est_ofo,mex_est,by="CODE")
mexico_dip_2021_est_ofo$ganador <- factor(mexico_dip_2021_est_ofo$ganador, levels = c("Morena y aliados (PVEM, PT)", "Oposicion (PAN, PRI, PRD, MC)"))
ggplot(mexico_dip_2021_est_ofo)+
  geom_sf(aes(geometry=geometry,fill=ganador), color="white", size = 1.2)+
  theme_personal() +
  scale_fill_manual(values=c("firebrick3","dodgerblue4")) +
  labs(title = "Coalicion ganadora-por entidad federativa",
       subtitle="Elección federal de 2021",
       fill="Coalición",
       caption="Con base en los datos de los cómputo distritales del INE\nRealización propia")
ggsave(
  "mexico_dip_2021_est_ofo.png",
  plot=last_plot(),
  width = 29.7, height = 21, units = "cm",
  dpi=320)

mexico_dip_2021_cir_coa<-aggregate(cbind(PAN,PRI,PRD,PVEM,PT,MC,MORENA,PES,RSP,FXM,CI,PAN_PRI_PRD,PAN_PRI,PAN_PRD,PRI_PRD,PVEM_PT_MORENA,PVEM_PT,PVEM_MORENA,PT_MORENA,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_cir_coa<-mexico_dip_2021_cir_coa %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100,
    winner=ifelse(MORENA+PVEM+PT+PVEM_PT_MORENA+PVEM_PT+PVEM_MORENA+PT_MORENA>PAN+PRI+PRD+PAN_PRI_PRD+PAN_PRI+PAN_PRD+PRI_PRD,"Juntos Hacemos Historia","Va por México"),
    geometry=mex_cir$geometry)
summary (mexico_dip_2021_cir_coa) #CIRCUNSCRIPCION
ggplot(mexico_dip_2021_cir_coa)+
  geom_sf(aes(geometry=geometry,fill=winner))+
  theme_personal()


mexico_dip_2021_cir_par<-aggregate(cbind(totalPAN,totalPRI,totalPRD,totalPVEM,totalPT,MC,totalMORENA,PES,RSP,FXM,CI,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CIRCUNSCRIPCION, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_cir_par<-mexico_dip_2021_cir_par %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100,
    ganador=ifelse(totalMORENA>totalPAN & totalMORENA>totalPRI,"MORENA",
                   ifelse(totalPAN>totalPRI,"PAN","PRI")),
    geometry=mex_cir$geometry)
head (mexico_dip_2021_cir_par)
summary (mexico_dip_2021_cir_par)
ggplot(mexico_dip_2021_cir_par)+
  geom_sf(aes(geometry=geometry,fill=ganador))+
  theme_personal()


mexico_dip_2021_urb_coa<-aggregate(cbind(PAN,PRI,PRD,PVEM,PT,MC,MORENA,PES,RSP,FXM,CI,PAN_PRI_PRD,PAN_PRI,PAN_PRD,PRI_PRD,PVEM_PT_MORENA,PVEM_PT,PVEM_MORENA,PT_MORENA,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CASILLA, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_urb_coa<-mexico_dip_2021_urb_coa %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100)
head (mexico_dip_2021_urb_coa)
summary (mexico_dip_2021_urb_coa)
mexico_dip_2021_urb_coa$LISTA_NOMINAL

mexico_dip_2021_urb_par<-aggregate(cbind(totalPAN,totalPRI,totalPRD,totalPVEM,totalPT,MC,totalMORENA,PES,RSP,FXM,CI,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION) ~ CASILLA, data = mexico_dip_2021, FUN = sum, na.rm = FALSE)
mexico_dip_2021_urb_par<-mexico_dip_2021_urb_par %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100)
head (mexico_dip_2021_urb_par)
summary (mexico_dip_2021_urb_par)
mexico_dip_2021_urb_par$LISTA_NOMINAL

mexico_dip_2021_cand<-read.csv("Elecciones/2021/Diputaciones_candidatura_2021.csv")
summary (mexico_dip_2021_cand)
mexico_dip_2021_cand$PARTIDO_CI<-gsub("-","_",mexico_dip_2021_cand$PARTIDO_CI)
sort(unique(mexico_dip_2021_cand$PARTIDO_CI))
mexico_dip_2021_cand<-mexico_dip_2021_cand %>%
  rename (
    ID_ESTADO=ï..ESTADO,
    ID_DISTRITO=DISTRITO
  ) %>%
  mutate (
    PARTIDO_CI=factor(PARTIDO_CI),
    CANDIDATURA_PROPIETARIA=factor(CANDIDATURA_PROPIETARIA),
    CANDIDATURA_SUPLENTE=factor(CANDIDATURA_SUPLENTE))
summary (mexico_dip_2021_cand$CANDIDATURA_PROPIETARIA)
summary (mexico_dip_2021_cand$PARTIDO_CI)
view(filter(mexico_dip_2021_cand,ID_ESTADO==9))
filter(mexico_dip_2021_cand, CANDIDATURA_PROPIETARIA=="ADELA RAMOS JUAREZ")



#####Computo RP####
lugar <- function(n) function(x) order(x, decreasing = TRUE)[n]
mexico_dip_2021_rp<-read.csv("Elecciones/2021/RP/diputaciones.csv")
summary(mexico_dip_2021_rp)
mexico_dip_2021_rp<-mexico_dip_2021_rp %>%
  rename (
    NO_REGISTRADOS=CANDIDATO.A.NO.REGISTRADO.A,
    NULOS=VOTOS.NULOS,
    TOTAL_VOTOS=TOTAL_VOTOS_CALCULADOS,
  ) %>%
  mutate (
    FECHA_HORA=NULL,
    ganador=ifelse(PAN>PRI & PAN>PRD & PAN>PVEM & PAN>PT & PAN>MORENA & PAN>MC & PAN>PES & PAN>RSP & PAN>FXM,"PAN",
                   ifelse (PRI>PRD & PRI>PVEM & PRI>PT & PRI>MORENA & PRI>MC & PRI>PES & PRI>RSP & PRI>FXM,"PRI",
                           ifelse(PRD>PVEM & PRD>PT & PRD>MORENA & PRD>MC & PRD>PES & PRD>RSP & PRD>FXM,"PRD",
                                  ifelse(PVEM>PT & PVEM>MORENA & PVEM>MC & PVEM>PES & PVEM>RSP & PVEM>FXM,"PVEM",
                                         ifelse(PT>MORENA & PT>MC & PT>PES & PT>RSP & PT>FXM,"PT",
                                                ifelse(MORENA>MC & MORENA>PES & MORENA>RSP & MORENA>FXM,"MORENA",
                                                       ifelse(MC>PES & MC>RSP & MC>FXM,"MC",
                                                              ifelse(PES>RSP & PES>FXM,"PES",
                                                                     ifelse(RSP>FXM,"RSP","FXM"))))))))) 
    )
head(mexico_dip_2021_rp)
view(mex_dif)
mex_dif<-mex_dif[order(mex_dif$entidad,mex_dif$distrito_f),] 
ggplot (mex_dif %>% filter(entidad==1))+
  geom_sf()+
  theme_personal () #ags
ggplot (mex_dif %>% filter(entidad==2))+
  geom_sf()+
  theme_personal () #bcn
ggplot (mex_dif %>% filter(entidad==3))+
  geom_sf()+
  theme_personal () #bcs
ggplot (mex_dif %>% filter(entidad==4))+
  geom_sf()+
  theme_personal () #cam
ggplot (mex_dif %>% filter(entidad==5))+
  geom_sf()+
  theme_personal () #coa
ggplot (mex_dif %>% filter(entidad==6))+
  geom_sf()+
  theme_personal () #col
ggplot (mex_dif %>% filter(entidad==7))+
  geom_sf()+
  theme_personal () #chs
ggplot (mex_dif %>% filter(entidad==8))+
  geom_sf()+
  theme_personal () #chi
ggplot (mex_dif %>% filter(entidad==9))+
  geom_sf()+
  theme_personal () #cdm
ggplot (mex_dif %>% filter(entidad==10))+
  geom_sf()+
  theme_personal () #dur
summary(mexico_dip_2021_rp)
id_local<-cbind(1:300)
mexico_dip_2021_rp <- mexico_dip_2021_rp %>%
  mutate(
   id_base=id_local 
  ) 

####Ciudad de Mexico####
summary(mex_sec)
cdm_dip_2021_sec<-filter(mexico_dip_2021_sec, ID_ESTADO=="9") 
summary(cdm_dip_2021_sec)
cdm_dip_2021_sec <-cdm_dip_2021_sec %>%
  mutate (
    PARTICIPACION_FACTOR=ifelse(PARTICIPACION>=0 & PARTICIPACION<=47.51,"0%-47.51%",
                                ifelse(PARTICIPACION>47.51 & PARTICIPACION<=53.90,"47.52%-53.90%",
                                       ifelse(PARTICIPACION>53.90 & PARTICIPACION<=60,"53.91%-60%","60.1%-100%"))),
    LISTA_NOMINAL_FACTOR=ifelse(LISTA_NOMINAL>=0 & LISTA_NOMINAL<=981,"0-982",
                                ifelse(LISTA_NOMINAL>981 & LISTA_NOMINAL<=1256,"982-1256",
                                       ifelse(LISTA_NOMINAL>1256 & LISTA_NOMINAL<=1610,"1257-1610","1611-14276"))),
    VXM=PAN+PRI+PRD+PAN_PRI_PRD+PAN_PRI+PAN_PRD+PRI_PRD,
    JHH=PVEM+PT+MORENA+PVEM_PT_MORENA+PVEM_PT+PT_MORENA,
    shVXM=(VXM/TOTAL_VOTOS)*100,
    shJHH=(JHH/TOTAL_VOTOS)*100,
    winner=ifelse(VXM>JHH,"Va Por Mexico","Morena y aliados"),
    colorVXM=ifelse(shVXM>=0 & shVXM<10,"#EBF5FB",
                    ifelse(shVXM>=10 & shVXM<20,"#D6EAF8",
                           ifelse(shVXM>=20 & shVXM<30,"#AED6F1",
                                  ifelse(shVXM>=30 & shVXM<40,"#85C1E9",
                                         ifelse(shVXM>=40 & shVXM<50,"#5DADE2",
                                                ifelse(shVXM>=50 & shVXM<60,"#3498DB",
                                                       ifelse(shVXM>=60 & shVXM<70,"#2E86C1",
                                                              ifelse(shVXM>=70 & shVXM<80,"#2874A6",
                                                                     ifelse(shVXM>=80 & shVXM<90,"#21618C","#1B4F72"))))))))),
    colorVXM=factor(colorVXM),
    labelVXM=ifelse(shVXM>=0 & shVXM<10,"0%-9.9%",
                    ifelse(shVXM>=10 & shVXM<20,"10%-19.9%",
                           ifelse(shVXM>=20 & shVXM<30,"20%-29.9%",
                                  ifelse(shVXM>=30 & shVXM<40,"30%-39.9%",
                                         ifelse(shVXM>=40 & shVXM<50,"40%-49.9%",
                                                ifelse(shVXM>=50 & shVXM<60,"50%-59.9%",
                                                       ifelse(shVXM>=60 & shVXM<70,"60%-69.9%",
                                                              ifelse(shVXM>=70 & shVXM<80,"70%-79.9%",
                                                                     ifelse(shVXM>=80 & shVXM<90,"80%-89.9%","90%-100%"))))))))),
    labelVXM=factor(colorVXM)
    )
summary(cdm_dip_2021_sec)
ggplot(data=cdm_dip_2021_sec, aes(x=PARTICIPACION,y=shJHH))+
  geom_point()
ggplot(data=cdm_dip_2021_sec, aes(x=PARTICIPACION,y=shVXM))+
  geom_point()

cdm_sec <-filter (mex_sec, entidad==9)
ggplot (cdm_sec) +
  geom_sf() +
  theme_map ()
head (cdm_sec)


cdm_dip_2021_sec<-left_join(x=cdm_dip_2021_sec, y=cdm_sec, by=c("SECCION"="seccion"))
view(cdm_dip_2021_sec)
head(mex_sec)
ggplot(data=cdm_dip_2021_sec)+
  geom_sf (aes(geometry=geometry, fill=factor(PARTICIPACION_FACTOR)))+
  theme_map()
ggplot(data=cdm_dip_2021_sec)+
  geom_sf (aes(geometry=geometry, fill=factor(winner)))+
  theme_map()
ggplot(data=cdm_dip_2021_sec)+
  geom_sf (aes(geometry=geometry,fill=colorVXM))+
  scale_fill_identity (guide = "legend",labels=cdm_dip_2021_sec$labelVXM,breaks=cdm_dip_2021_sec$colorVXM)+
  labs(color="labelVXM")+ 
  theme_map() +
  theme(legend.position="right")
  
ggplot(data=cdm_dip_2021_sec)+
  geom_sf (aes(geometry=geometry, fill=factor(CASILLA)))+
  theme_map()
ggplot(data=cdm_dip_2021_sec)+
  geom_sf (aes(geometry=geometry, fill=factor(ID_DISTRITO)))+
  theme_map()
ggplot(data=cdm_dip_2021_sec)+
  geom_sf (aes(geometry=geometry, fill=factor(municipio)))+
  theme_map()

cdm_dip_2021_urb<-filter(cdm_dip_2021_sec,CASILLA=="Urbana")
summary(cdm_dip_2021_urb)
ggplot(data=cdm_dip_2021_urb)+
  geom_sf (aes(geometry=geometry, fill=factor(PARTICIPACION_FACTOR)))+
  theme_map()
ggplot(data=cdm_dip_2021_urb)+
  geom_sf (aes(geometry=geometry, fill=factor(WINNER)))+
  theme_map()




cdm_mun<-filter(mex_mun,CVE_ENT=="09")




bju_sec <-filter (cdm_sec, municipio==14)
nrow (bju_sec)
sort((unique(cdm_sec$municipio)))
head(bju_sec)
sort(unique(bju_sec$seccion))
bju_sec <- bju_sec %>%
  mutate (
    seccion_number=ifelse (seccion %in% c(4269:4299),"4200-4299",
                           ifelse (seccion %in% c(4300:4349),"4300-4349",
                                   ifelse (seccion %in% c(4350:4399),"4350-4399",
                                           ifelse(seccion %in% c(4400:4449),"4400-4449",
                                                  ifelse (seccion %in% c(4450:4499),"4350-4499","4500-4"))))))

ggplot (bju_sec) +
  geom_sf (color="white", size=0.15) +
  theme_map ()



cdm_map<-ggplot (cdm_mun)+
  geom_sf(aes (fill=factor(NOM_MUN)), color="white", size=1.25)+
  theme_map()
view(cdm_mun)

sort(unique(cdm_pre_00$seccion))



cdm_dip_2021_mun<-aggregate(cbind (PAN,PRI,PRD,PVEM,PT,MC,MORENA,PES,RSP,FXM,CI,PAN_PRI_PRD,PAN_PRI,PAN_PRD,PRI_PRD,PVEM_PT_MORENA,PVEM_PT,PT_MORENA,VXM,JHH,NO_REGISTRADOS,NULOS,TOTAL_VOTOS,LISTA_NOMINAL,PARTICIPACION)~ID_ESTADO+NOMBRE_ESTADO+municipio,data=cdm_dip_2021_sec, FUN=sum, na.rm = FALSE)
summary (cdm_dip_2021_mun)
cdm_dip_2021_mun <-cdm_dip_2021_mun %>%
  mutate (
    PARTICIPACION=(TOTAL_VOTOS/LISTA_NOMINAL)*100,
    WINNER=ifelse (VXM>JHH,"Va por Mexico","Juntos hacemos historia")
  )
head(mex_mun)
cdm_mun<-filter(mex_mun,CVE_ENT=="09") %>%
  mutate (
    CVE_MUN=as.numeric(CVE_MUN)
  )
summary (cdm_mun)
head (cdm_mun)
str(cdm_mun$CVE_MUN)
str(cdm_dip_2021_mun$municipio)
cdm_dip_2021_mun<-left_join(cdm_dip_2021_mun,cdm_mun,by=c("municipio"="CVE_MUN"))
summary (cdm_dip_2021_mun)
ggplot(cdm_dip_2021_mun)+
  geom_sf(aes(geometry=geometry,fill=factor(WINNER)))+
  theme_map()


bju_dip_2021<-filter(cdm_dip_2021_sec,municipio==14)
bju_dip_2021<-bju_dip_2021 %>%
  mutate (
    PARTICIPACION_FACTOR=ifelse(PARTICIPACION>=0 & PARTICIPACION<=61.38,"42.57%-61.38%",
                                ifelse(PARTICIPACION>61.38 & PARTICIPACION<=63.63,"61.39%-63.63%",
                                       ifelse(PARTICIPACION>63.63 & PARTICIPACION<=66.31,"63.64%-66.31%","66.32%-72.13%"))),
    PARTICIPACION_MEDIA=ifelse(PARTICIPACION>=mean(PARTICIPACION),1,0),
    JHH=PVEM+PT+MORENA+PVEM_PT_MORENA+PVEM_PT+PT_MORENA,
    shVXM=(VXM/TOTAL_VOTOS)*100,
    shJHH=(JHH/TOTAL_VOTOS)*100,
    shVXM_MEDIA=ifelse(VXM>=mean(VXM),1,0),
    shJHH_MEDIA=ifelse(JHH>=mean(JHH),1,0),
    WINNER=ifelse(VXM>JHH,"Vamos por Mexico","Juntos Hacemos Historia"),
    shDIST=shVXM-shJHH)
summary (bju_dip_2021)
view(bju_dip_2021)
ggplot (data=bju_dip_2021) +
  geom_sf(aes(geometry=geometry, fill=factor(PARTICIPACION_FACTOR))) +
  theme_map()
ggplot (data=bju_dip_2021) +
  geom_sf(aes(geometry=geometry, fill=factor(PARTICIPACION_MEDIA))) +
  theme_map()
ggplot (data=bju_dip_2021) +
  geom_sf(aes(geometry=geometry, fill=factor(shVXM_MEDIA))) +
  theme_map()
ggplot (data=bju_dip_2021) +
  geom_sf(aes(geometry=geometry, fill=factor(shJHH_MEDIA))) +
  theme_map()
ggplot (data=bju_dip_2021) +
  geom_sf(aes(geometry=geometry, fill=factor(WINNER))) +
  theme_map()
ggplot(bju_dip_2021, aes(x=PARTICIPACION,y=shJHH))+
  geom_point()+
  geom_smooth(method=lm,color="red", se=FALSE) +
  theme_igray ()

####Zona metropolitana####
zmvm_lista<-data.frame(municipio=c("Azcapotzalco","Coyoacan","Cuajimalpa de Morelos","Gustavo A. Madero",
                                   "Iztacalco","Iztapalapa","La Magdalena Contreras","Milpa Alta","Alvaro Obregon",
                                   "Tlahuac","Tlalpan","Xochimilco","Benito Juarez", ))