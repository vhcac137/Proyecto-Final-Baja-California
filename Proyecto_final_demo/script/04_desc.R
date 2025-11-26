#**********#
#**********#
#
#                        Trabajo Final del curso de Demografia
#                                     2026-1
#                             Facultad de ciencias UNAM
#                         Tabla de Mortalidad Baja California 2010, 2020
#                                   Descomposición
#
#         Creado por:               Carbajal Alfaro Victor Hugo
#                                   Uribe Olvera Ian Daniel
#         Fecha de creación:        04/11/2025
#         Actualizado por:          Carbajal Alfaro Victor Hugo 
#                                   Uribe Olvera Ian Daniel
#         Fecha de actualización:   17/11/2025
#         Contacto:                 vhca.c137@ciencias.unam.mx
#                                   iandanieluribeolvera@ciencias.unam.mx
#
#
#**********#
#**********#


#Preámbulo ----

## Limpieza de gráficos ----
graphics.off()


## Limpieza de memoria ----
rm(list = ls())


## Carga de paquetes y funciones ----
source("script/funciones.R")
library(readxl)
library(reshape2)
library(lubridate)
library(ggplot2)
library(data.table)
library(dplyr)
library(knitr)
library(tidyr)

## Carga de tablas de datos ----  
lt_output <- fread("data/lt_bajacal.csv")

# Función Arriaga ----
arriaga_decomp <- function(data, y1, y2, sex_filter) {
  
  # Filtrar año 1 ----
  dt1 <- data[year == y1 & sex == sex_filter, 
              .(age, lx, Lx, Tx)]
  
  # Filtrar año 2 ----
  dt2 <- data[year == y2 & sex == sex_filter, 
              .(age, lx, Lx, Tx)]
  
  # Asegurar que todo sea numérico 
  dt1[, `:=`(lx = as.numeric(lx), Lx = as.numeric(Lx), Tx = as.numeric(Tx))]
  dt2[, `:=`(lx = as.numeric(lx), Lx = as.numeric(Lx), Tx = as.numeric(Tx))]
  
  # Validar l_0 
  l0_1 <- if(dt1$lx[1] == 0) 1 else dt1$lx[1]
  
  dt_calc <- data.table(
    age = dt1$age,
    lx1 = dt1$lx, Lx1 = dt1$Lx, Tx1 = dt1$Tx,
    lx2 = dt2$lx, Lx2 = dt2$Lx, Tx2 = dt2$Tx
  )
  
  # Variables desplazadas (lead) 
  dt_calc[, `:=`(
    lx1_next = shift(lx1, type = "lead", fill = 0),
    lx2_next = shift(lx2, type = "lead", fill = 0),
    Tx2_next = shift(Tx2, type = "lead", fill = 0)
  )]
  
  # Fórmula de la descomposicion ----
  suppressWarnings({
    dt_calc[, delta := (lx1 / l0_1) * ( (Lx2/lx2) - (Lx1/lx1) ) + 
              (Tx2_next / l0_1) * ( (lx1/lx2) - (lx1_next/lx2_next) ) ]
    
    # Último grupo de edad ----
    n <- nrow(dt_calc)
    dt_calc[n, delta := (lx1 / l0_1) * ( (Tx2/lx2) - (Tx1/lx1) )]
  })
  
  # Limpiar Na`s
  dt_calc[is.nan(delta) | is.infinite(delta) | is.na(delta), delta := 0]
  
  return(data.table(
    periodo = paste(y1, y2, sep = "-"),
    sex = sex_filter,
    age = dt_calc$age,
    contribution = round(dt_calc$delta, 4)
  ))
}



# Cálculos ----
res <- rbind(
  arriaga_decomp(lt_output, 2010, 2019, "m"),
  arriaga_decomp(lt_output, 2010, 2019, "f"),
  arriaga_decomp(lt_output, 2019, 2021, "m"),
  arriaga_decomp(lt_output, 2019, 2021, "f")
)

# Gráfico ----
grafico <- ggplot(res, aes(x = age, y = contribution, fill = contribution > 0)) +
  geom_col() +
  facet_grid(periodo ~ sex, labeller = labeller(sex = c("m" = "Hombres", "f" = "Mujeres"))) +
  scale_fill_manual(
    values = c("TRUE" = "steelblue", "FALSE" = "firebrick"), 
    labels = c("Ganancia", "Pérdida"), 
    name = "Efecto"
  ) +
  labs( , y = "Años", x = "Edad") +
  theme_minimal() + theme(legend.position = "bottom")

print(grafico)

# Tabla ----
tabla_final <- res %>%
  mutate(columna = paste(ifelse(sex == "m", "Hombres", "Mujeres"), periodo)) %>%
  select(age, columna, contribution) %>%
  pivot_wider(names_from = columna, values_from = contribution) %>%
  rename(Edad = age) %>%
  mutate(Edad = as.character(Edad))

totales <- tabla_final %>%
  summarise(Edad = "TOTAL", across(where(is.numeric), sum))

bind_rows(tabla_final, totales) %>%
  kable(digits = 3, caption = "Contribución a la Esperanza de Vida por Edad")

kable(tabla_final)
