library(dplyr)
library(ggplot2)
library(lubridate)

data("lakers")
View(lakers)


###seleccion_de_los_datos_para_el__dataframe_de_kobe###

###racha_de_anotacion###

total_anotacion_team  <- lakers %>% 
  filter(team == "LAL",
         points >= 0 ) %>%
  summarise(anotacion_lakers = n())

total_anotacion_kobe  <- lakers %>% 
                    filter(player == "Kobe Bryant",
                    points >= 0 ) %>%
                    summarise(anotacion_kobe = n())

participacion = total_anotacion_kobe / total_anotacion_team * 100


distribucion_total <- lakers %>% filter(player == "Kobe Bryant", points >= 0) %>%
  group_by(points) %>%
  summarise(totales = n())  


formas_distribucion <-lakers %>% filter(player == "Kobe Bryant", points >= 0) %>%  
  group_by(points, opponent) %>% 
  summarise(totales = n())


distribucion_0  <- formas_distribucion %>% filter(points == 0)

distribucion_1  <- formas_distribucion %>% filter(points == 1)

distribucion_2  <- formas_distribucion %>% filter(points == 2)

distribucion_3  <- formas_distribucion %>% filter(points == 3)


este_0 <- distribucion_0 %>% filter(opponent == "ATL"|
                                    opponent == "BOS"|
                                    opponent == "CHA"|
                                    opponent == "CHI"|
                                    opponent == "CLE"|
                                    opponent == "NJN"|
                                    opponent == "NYK"|
                                    opponent == "PHI"|
                                    opponent == "TOR"|
                                    opponent == "DET"|
                                    opponent == "IND"|
                                    opponent == "MIL"|
                                    opponent == "ORL"|
                                    opponent == "MIA"|
                                    opponent == "WAS")
mean(este_0$totales)
min(este_0$totales)
max(este_0$totales)


este_1 <- distribucion_1 %>% filter(opponent == "ATL"|
                                      opponent == "BOS"|
                                      opponent == "CHA"|
                                      opponent == "CHI"|
                                      opponent == "CLE"|
                                      opponent == "NJN"|
                                      opponent == "NYK"|
                                      opponent == "PHI"|
                                      opponent == "TOR"|
                                      opponent == "DET"|
                                      opponent == "IND"|
                                      opponent == "MIL"|
                                      opponent == "ORL"|
                                      opponent == "MIA"|
                                      opponent == "WAS")
mean(este_1$totales)
min(este_1$totales)
max(este_1$totales)


este_2 <- distribucion_2 %>% filter(opponent == "ATL"|
                                      opponent == "BOS"|
                                      opponent == "CHA"|
                                      opponent == "CHI"|
                                      opponent == "CLE"|
                                      opponent == "NJN"|
                                      opponent == "NYK"|
                                      opponent == "PHI"|
                                      opponent == "TOR"|
                                      opponent == "DET"|
                                      opponent == "IND"|
                                      opponent == "MIL"|
                                      opponent == "ORL"|
                                      opponent == "MIA"|
                                      opponent == "WAS")


mean(este_2$totales)
min(este_2$totales)
max(este_2$totales)





este_3 <- distribucion_3 %>% filter(opponent == "ATL"|
                                      opponent == "BOS"|
                                      opponent == "CHA"|
                                      opponent == "CHI"|
                                      opponent == "CLE"|
                                      opponent == "NJN"|
                                      opponent == "NYK"|
                                      opponent == "PHI"|
                                      opponent == "TOR"|
                                      opponent == "DET"|
                                      opponent == "IND"|
                                      opponent == "MIL"|
                                      opponent == "ORL"|
                                      opponent == "MIA"|
                                      opponent == "WAS")

mean(este_3$totales)
min(este_3$totales)
max(este_3$totales)

oeste_0  <- distribucion_0 %>% filter(opponent == "DAL"|
                                        opponent == "DEN"|
                                        opponent == "GSW"|
                                        opponent == "HOU"|
                                        opponent == "LAC"|
                                        opponent == "MEM"|
                                        opponent == "MIN"|
                                        opponent == "NOH"|
                                        opponent == "OKC"|
                                        opponent == "PHX"|
                                        opponent == "POR"|
                                        opponent == "SAC"|
                                        opponent == "SAS"|
                                        opponent == "UTA")

mean(oeste_0$totales)
min(oeste_0$totales)
max(oeste_0$totales)

oeste_1  <- distribucion_1 %>% filter(opponent == "DAL"|
                                        opponent == "DEN"|
                                        opponent == "GSW"|
                                        opponent == "HOU"|
                                        opponent == "LAC"|
                                        opponent == "MEM"|
                                        opponent == "MIN"|
                                        opponent == "NOH"|
                                        opponent == "OKC"|
                                        opponent == "PHX"|
                                        opponent == "POR"|
                                        opponent == "SAC"|
                                        opponent == "SAS"|
                                        opponent == "UTA")
 
mean(oeste_1$totales)
min(oeste_1$totales)
max(oeste_1$totales)



 
oeste_2  <- distribucion_2 %>% filter(opponent == "DAL"|
                                        opponent == "DEN"|
                                        opponent == "GSW"|
                                        opponent == "HOU"|
                                        opponent == "LAC"|
                                        opponent == "MEM"|
                                        opponent == "MIN"|
                                        opponent == "NOH"|
                                        opponent == "OKC"|
                                        opponent == "PHX"|
                                        opponent == "POR"|
                                        opponent == "SAC"|
                                        opponent == "SAS"|
                                        opponent == "UTA") 

mean(oeste_2$totales)
min(oeste_2$totales)
max(oeste_2$totales)


oeste_3  <- distribucion_3 %>% filter(opponent == "DAL"|
                                        opponent == "DEN"|
                                        opponent == "GSW"|
                                        opponent == "HOU"|
                                        opponent == "LAC"|
                                        opponent == "MEM"|
                                        opponent == "MIN"|
                                        opponent == "NOH"|
                                        opponent == "OKC"|
                                        opponent == "PHX"|
                                        opponent == "POR"|
                                        opponent == "SAC"|
                                        opponent == "SAS"|
                                        opponent == "UTA")


mean(oeste_3$totales)
min(oeste_3$totales)
max(oeste_3$totales)

###actuaccion_contra_los_equipos_de_las_conferencias###

equipos_este <- c("ATL", "BOS", "NJN", "CHA", "CHI", "CLE", "DET", "IND", "MIA", "MIL", "NYK", "ORL", "PHI", "TOR", "WAS")
actuacion_kobe <- c(58, 86, 54, 37, 71, 64, 87, 94, 69, 74, 89, 110, 70, 74, 61 )

kobe_en_el_este <- data.frame(equipos_este, actuacion_kobe)
View(kobe_en_el_este)

mean(kobe_en_el_este$actuacion_kobe)
min(kobe_en_el_este$actuacion_kobe)
max(kobe_en_el_este$actuacion_kobe)


equipos_oeste <- c("DAL", "DEN", "GSW", "HOU", "LAC", "MEM", "MIN", "NOH", "OKC", "PHX", "POR", "SAC", "SAS", "UTA")
actuacion_de_kobe <- c(113, 164, 111, 145, 146, 127, 147, 130, 117, 162, 162, 150, 99, 74)

kobe_en_el_oeste <- data.frame(equipos_oeste, actuacion_de_kobe)

mean(kobe_en_el_oeste$actuacion_de_kobe)
min(kobe_en_el_oeste$actuacion_de_kobe)
max(kobe_en_el_oeste$actuacion_de_kobe)



###acciones_utilizados_por_kobe_y_equipo###

acciones_equipo <-lakers %>% filter(team == "LAL") %>% 
  group_by(type) %>% 
  summarise(actions = n())
  


acciones_kobe <-lakers %>% filter(player == "Kobe Bryant") %>%  
  group_by(type) %>% 
  summarise(actions = n())


otras_estadisticas_kobe <-lakers %>% filter(player == "Kobe Bryant") %>%  
  group_by(etype) %>% 
  summarise(actions = n())

otras_estadisticas_equipo <-lakers %>% filter(team == "LAL") %>% 
  group_by(etype) %>% 
  summarise(actions = n())


###juegos_en_casa###

(nrow(lakers[lakers$game_type == "home",]) / nrow(lakers) * 100)


###tiros_errados_kobe_equipo###


aciertos_errores_equipo <- lakers %>% filter(team == "LAL") %>%
  group_by(result) %>%
  summarise(total = n())

aciertos_errores_kobe <- lakers %>% filter(player == "Kobe Bryant") %>%
  group_by(result) %>%
  summarise(total = n())


####graficos_de_los_datos####

####graficos_de_puntos_y_de_barras###


#### distribucion_de_tiros_en_el_este####

ggplot(data = este_0, aes(x = opponent, y = totales, color = opponent, fill = opponent)) + 
  geom_point(size = 5, shape = 19) +
  labs(title = "distribucion ", subtitle = "de acciones que no terminaron en punto en el este") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 10, family = "serif"))


ggplot(data = este_1, aes(x = opponent, y = totales, fill = opponent)) +
  geom_bar(stat = "identity")+
  labs(title = "distribucion ", subtitle = "de tiros de tiros libres en el este") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 10, family = "serif"))



ggplot(data = este_2, aes(x = opponent, y = totales, color = opponent, fill = opponent)) + 
  geom_point(size = 5, shape = 25) +
  labs(title = "distribucion ", subtitle = "de tiros de dos en el este") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 10, family = "serif"))



ggplot(data = este_3, aes(x = opponent, y = totales, fill = opponent)) +
  geom_bar(stat = "identity")+
  labs(title = "distribucion ", subtitle = "de tiros de dos en el este") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))


#### distribucion_de_tiros_en_el_oeste####


ggplot(data = oeste_0, aes(x = opponent, y = totales, color = opponent, fill = opponent)) + 
  geom_point(size = 5, shape = 15)  +
  labs(title = "distribucion ", subtitle = "de acciones que no terminaron en punto en el oeste") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 10, family = "serif"))


ggplot(data = oeste_1, aes(x = opponent, y = totales, fill = opponent)) +
  geom_bar(stat = "identity") +
  labs(title = "distribucion ", subtitle = "de tiros de tiros libres en el oeste") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))


ggplot(data = oeste_2, aes(x = opponent, y = totales, color = opponent, fill = opponent)) + 
  geom_point(size = 5, shape = 22)  +
  labs(title = "distribucion ", subtitle = "de tiros de dos en el oeste") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))

ggplot(data = oeste_3, aes(x = opponent, y = totales, fill = opponent)) +
  geom_bar(stat = "identity") +
  labs(title = "distribucion ", subtitle = "de tiros de tres en el oeste") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))


#######actuaciones_de_kobe######


ggplot(data = kobe_en_el_oeste, aes(x = equipos_oeste, y = actuacion_de_kobe, fill = equipos_oeste)) +
  geom_bar(stat = "identity")+
  labs(title = "ACTUACION ", subtitle = "de kobe en el oeste") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))



ggplot(data = kobe_en_el_este, aes(x = equipos_este, y = actuacion_kobe, fill = equipos_este)) +
  geom_bar(stat = "identity") +
  labs(title = "ACTUACION ", subtitle = "de kobe en el  este") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))



####graficos_circulares####

####grafico_de_la_distribucion_de_anotacion####

valores  <- c("0pts", "1pts", "2pts", "3pts")


data_distribucion <- data.frame(distribucion_total, valores)


los_porcentajes <- data_distribucion %>% 
  group_by(totales, valores) %>%
  count() %>%
  ungroup() %>%
  mutate(porcentaje = totales / sum(totales) * 100)


ggplot(data = los_porcentajes,
       aes(x = "", y = porcentaje, fill = valores)) +
  geom_bar(stat = "identity") + 
  geom_text(aes(label = paste0(round(porcentaje,),"%")),
            position = position_stack(vjust = 0.5)) +
  coord_polar(theta = "y") +
  theme_void() + 
  labs(title = "Distribucion ", subtitle = "de los tiros de kobe") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))


####aciertos_y_fallas_de_kobe####

porcentaje_aciertos <- aciertos_errores_kobe %>% 
  group_by(total) %>%
  count() %>%
  ungroup() %>%
  mutate(porcentaje = total / sum(total) * 100)

resultados <- c("sin lanzamiento", "errores", "aciertos")

data.aciertos <- data.frame(porcentaje_aciertos, resultados)


ggplot(data = data.aciertos,
       aes(x = "", y = porcentaje, fill = resultados)) +
  geom_bar(stat = "identity") + 
  geom_text(aes(label = paste0(round(porcentaje,),"%")),
            position = position_stack(vjust = 0.5)) +
  coord_polar(theta = "y") +
  theme_void() + 
  labs(title = "diferencia ", subtitle = "entre los aciertos y errores") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))


####diferencia_entre_los_tiros_libres_y_los_demas#####

###KOBE####

porcentaje_de_tiros <- otras_estadisticas_kobe %>% 
  filter(etype == "shot"| etype == "free throw") %>% 
  group_by(etype, actions) %>%
  count() %>%
  ungroup() %>%
  mutate(porcentaje = actions / sum(actions) * 100)


ggplot(data = porcentaje_de_tiros,
       aes(x = "", y = porcentaje, fill = etype)) +
  geom_bar(stat = "identity") + 
  geom_text(aes(label = paste0(round(porcentaje,),"%")),
            position = position_stack(vjust = 0.5)) +
  coord_polar(theta = "y") +
  theme_void() + 
  labs(title = "formas ", subtitle = "de como anoto kobe") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))

#####EQUIPO#####


porcentaje_del_tiros_equipo <- otras_estadisticas_equipo %>% 
  filter(etype == "shot"| etype == "free throw") %>% 
  group_by(etype, actions) %>%
  count() %>%
  ungroup() %>%
  mutate(porcentaje = actions / sum(actions) * 100)


ggplot(data = porcentaje_del_tiros_equipo,
       aes(x = "", y = porcentaje, fill = etype)) +
  geom_bar(stat = "identity") + 
  geom_text(aes(label = paste0(round(porcentaje,),"%")),
            position = position_stack(vjust = 0.5)) +
  coord_polar(theta = "y") +
  theme_void() + 
  labs(title = "formas ", subtitle = "de como anoto el equipo") +
  theme(plot.title = element_text(size = 25, family = "serif")) +
  theme(plot.subtitle = element_text(size = 15, family = "serif"))






