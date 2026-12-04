library(dplyr)
library(ggplot2)
library(tidyr)
library(RColorBrewer)

#===TASK 1: Data pre-processing ===

# La función require una carpeta de datos organizados de tal manera que tengas la misma cantidad de replicados para las dos condiciones. 
# La primera condición la guardará como data1 y la segunda condición como data2, de manera que se pueda llamar con la sintaxis $data1. 
#  Parametros:
#   - path: el path relativo de la carpeta data donde se encuentran los datos.
open_files <- function(path){
    old <- setwd(path)
  on.exit(setwd(old))

  files <- list.files()
  data <- lapply(files, read.delim)

  data1 <- data[1:(length(data)/2)]
  data1 <- do.call(rbind, data1)
  data2 <- data[(length(data)/2):length(data)]
  data2 <- do.call(rbind, data2)
  return(list(data1 = data1, data2 = data2))
}
data <- open_files('data')
data_no_ara <- data$data1
data_Ara <- data$data2

# We'll upload the replicates for the data and rename 0D600 column to distinguish between replicates.


      #(After checking in the console no error was found, only missing values in some cells, which has 
      #to be taken in account when doing operations beyond


# We'll use the function full_join() that joins the columns matching by 'Cepa' and 'Tiempo'. 


# Once we have all the OD600 columns added, we are going to arrange the rows following the order indicated. 
#First we define the order we want by turning the column cepa into factors and then establishing the levels




#Now we have to repeat the work with the treated replicates:



#Again, we have to rearrange rows in the desired order


#Done this, we calculate mean and standard deviation


#gr_curves_Ara #Decomment this to show the generated dataframe
#(By this moment, task 1 is completed with both experiments(with and without Arabinose)

#===TASK2: Data visualization===

# This function is going to elongate the table, removing the four columns dedicated to each replicate to one, and create another column where 
# we are going to locate the name of each replicate for each value. We need to change this to graphicate.
gr_long <- gr_curves %>%
  pivot_longer(cols = OD600_1:OD600_4, names_to = "replica", values_to = "OD600") %>%
  as.data.frame()

# The following column plot represent all the replicates, all in one plot (the first)
# and separately. Also in the separate ones there are represented the points. Maybe
# it'll help to identificate the outliers. 
ggplot(gr_long, aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col()+
  facet_wrap(.~Cepa)

ggplot(subset(gr_long, Cepa == 'WT'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
   facet_wrap(.~Cepa)

ggplot(subset(gr_long, Cepa == 'ΔpiPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
   facet_wrap(.~Cepa)


ggplot(subset(gr_long, Cepa == 'ΔpiPolB+piPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
   facet_wrap(.~Cepa)


# This plot it to see the groth tendency with the error bar represented. 
ggplot(gr_curves, aes(x=Tiempo, y=OD600_mean, color = Cepa))+
  geom_line()+
  geom_point()+
  geom_errorbar(aes(ymin = OD600_mean - OD600_sd, 
                ymax = OD600_mean + OD600_sd))+
  facet_wrap(~Cepa)+
  labs(title = 'E. coli growth over time between mutants and WT (WITHOUT ARABINOSE)', 
        y = 'OD600 mean', x = 'Time')+
  scale_color_manual(values = c('WT' = "#E5989B", 
                                'ΔpiPolB+piPolB' = "#acf170",
                                'ΔpiPolB' = "#4ce7ec"))+
  theme_bw()


  
#Now we have to plot the Arabinose data. First of all, we have to adapt our data to a "long" dataframe useful in ggplot.

gr_long_Ara <- gr_curves_Ara %>%
  pivot_longer(cols = OD600_A1:OD600_A7, names_to = "replica", values_to = "OD600") %>%
  as.data.frame()

ggplot(gr_long_Ara, aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col()+
  facet_wrap(.~Cepa)

#Now plot individually each phenotype and its replicates:

ggplot(subset(gr_long_Ara, Cepa == 'WT'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
  facet_wrap(.~Cepa)

ggplot(subset(gr_long_Ara, Cepa == 'ΔpiPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
  facet_wrap(.~Cepa)

ggplot(subset(gr_long_Ara, Cepa == 'ΔpiPolB+piPolB'),  aes(x=Tiempo, y=OD600, fill = replica))+
  geom_col(position = 'dodge', width = 0.4)+
  geom_point(size = 2, aes(alpha = 0.7))+
  facet_wrap(.~Cepa)

#Now the last plot
ggplot(gr_curves_Ara, aes(x=Tiempo, y=OD600_mean, color = Cepa))+
  geom_line()+
  geom_point()+
  geom_errorbar(aes(ymin = OD600_mean - OD600_sd, 
                    ymax = OD600_mean + OD600_sd))+
  facet_wrap(~Cepa)+
  labs(title = 'E. coli growth over time between mutants and WT (WITH ARABINOSE)', 
       y = 'OD600 mean', x = 'Time')+
  scale_color_manual(values = c('WT' = "#E5989B", 
                                'ΔpiPolB+piPolB' = "#acf170",
                                'ΔpiPolB' = "#4ce7ec"))+
  theme_bw()

#Now to compare both conditions:
#First, create the data frame ggplot function needs as argument:
gr_compare<-bind_rows(
  gr_curves %>% select(Tiempo, Cepa, OD600_mean, OD600_sd) %>% mutate(Condition="Whithout Arabinose"),
  gr_curves_Ara %>% select(Tiempo, Cepa, OD600_mean, OD600_sd)%>% mutate(Condition='With Arabinose'))

ggplot(gr_compare, aes(x=Tiempo, y=OD600_mean, color = Cepa))+
  geom_line(linewidth=0.8)+
  geom_point(size=2)+
  geom_errorbar(aes(ymin = OD600_mean - OD600_sd, 
                    ymax = OD600_mean + OD600_sd),width=0.2)+
  facet_grid(Condition~Cepa)+
  labs(title = 'E. coli growth curves: testing Arabinose iPolB induction and phenotype rescue', 
       y = 'OD600 mean', x = 'Time')+
  scale_color_manual(values = c('WT' = "#E5989B", 
                                'ΔpiPolB+piPolB' = "#acf170",
                                'ΔpiPolB' = "#4ce7ec"))+
  theme_bw()

#===TASK3:Curve modelling and parametrization===
#Our data follow a sigmoid behavour so a simple exponential model doesn´t fit the curve.
#Gompertz is a better model for it. It include a parameter (K) for the maximum growth of bacteria.

##Gompertz
