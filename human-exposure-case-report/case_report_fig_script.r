# install.packages("languageserver")
# install.packages("readr")
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("patchwork")
# install.packages("viridis")
# install.packages("lubridate")
library(readr)
library(stringr)
library(ggplot2)
library(tidyr)
library(dplyr)
library(scales)
library(patchwork)
library(lubridate)
library(viridisLite)
library(viridis)

# Swine Surveillance data from OctoFlu
fluDF <- read_tsv('swine-surveillance-data.txt')
head(fluDF)
startDate <- as.Date("2021-10-01")
endDate <- as.Date("2023-09-31")


# Rel Freq graph for H1 and H3

h1h3Flu <- fluDF[fluDF$Date >= startDate & fluDF$Date <= endDate,]
# print(h1h3Flu)

# Combine H1 and H3 clade columns into single column called "Clade"
h1h3Flu <- h1h3Flu %>% mutate(Clade = coalesce(H1,H3)) %>% select(Strain, Date, Clade, State)
print(h1h3Flu)

# Round dates down to month, group data by month and clade, then calculate detection frequencies and relative detection frequencies
h1h3MonthDF <- h1h3Flu %>%
  mutate(month = floor_date(Date, "month")) %>%
  group_by(month,Clade) %>%
  summarize(N = n()) %>%
  mutate(freq = N / sum(N)) %>%
  ungroup() %>%
  complete(month, Clade, fill=list(N=0,freq=0))

# Colors for each H1 and H3 clade
# h1_1A.1.1.3 = '#D1BBD7'3
# h1_1A.3.3.2 = '#AE76A3'6
# h1_1A.3.3.3-c1 = '#882E72'9
# h1_1A.3.3.3-c3 = '#5289C7'12
# h1_1A.4 = '#90C987'16
# h1_1B.2.1 = '#CAE0AB'17
# h1_1B.2.2.1 = '#F6C141'20
# h1_1B.2.2.2 = '#E8601C'24
# h3_1990.4 = '#DC050C'26
# h3_1990.4.a= '#F1932D'22
# h3_1990.4.b1 = '#F7F056'18
# h3_1990.4.b2 = '#84FC69'
# h3_1990.4.i= '#4EB265'15
# h3_2010.1 = '#1965B0'10
# h3_2010.2 = '#7BAFDE'14
axis_size <- 20
axis_title_size <- 25
x_axis_angle <- 90

colorDF <- data.frame(
  Clade = c(unique(h1h3MonthDF$Clade)),
  color = c('#DC050C', '#F1932D', '#F7F056', '#84FC69', '#4EB265', '#D1BBD7', '#AE76A3', '#882E72', '#5289C7', '#90C987', '#CAE0AB','#F6C141', '#E8601C', '#1965B0', '#7BAFDE', '#777777')
)

# Merging the colors into the metadata dataframe
h1h3MonthDF <- left_join(h1h3MonthDF, colorDF, by='Clade')

# Create H1+H3 relative detection frequency plot
h1h3plt <- ggplot(h1h3MonthDF, aes(fill = Clade, y = freq, x = month)) + geom_area(color = "white") +
    scale_fill_manual(values = h1h3MonthDF$color) +
    scale_x_date(labels = date_format("%b. '%y"), breaks=date_breaks("1 month")) +
    scale_y_continuous(n.breaks = 10) +
    labs( x = "Time", y ="Relative Freq. of Detection", fill = "Clade") +
    guides(fill = guide_legend(nrow = 1)) +
    theme(
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(colour = "gray90"),
        panel.grid.minor = element_line(colour = "gray90"),
        axis.text = element_text(size=axis_size, face="bold"),
        axis.text.x = element_text(angle=x_axis_angle,vjust=0.5),
        axis.title.x = element_blank(),
        #axis.title.x = element_text(vjust=-1.0),
        axis.title = element_text(size=axis_title_size, vjust = -0.35, face="bold"),
        # legend.title = element_blank(),
        legend.position = "bottom",
        legend.title = element_text(size=axis_title_size, face="bold"),
        legend.text = element_text(size=axis_size),
        legend.box.background = element_rect(colour = "black"),
        
        plot.title = element_text(size = 25)
    ) 

# save plot as png
png(filename="h1h3cladeRelFreq.png",units = "in", width = 25, height = 15, res = 600)
plot(h1h3plt)
dev.off()

# Separating H3 only data
h3Flu <- fluDF[fluDF$Date >= startDate & fluDF$Date <= endDate,]
h3Flu <- h3Flu %>% drop_na(H3)
h3Flu <- h3Flu %>% rename(Clade = H3)
#h3Flu <- h3Flu %>% separate(H3, c('US', 'Clade'),sep = "\\|")
h3Flu <- h3Flu%>% select(-c(H1, Subtype, Strain))
h3MonthDF <- h3Flu %>%
  mutate(month = floor_date(Date, "month")) %>%
  group_by(month,Clade) %>%
  summarize(N = n()) %>%
  mutate(freq = N / sum(N)) %>%
  ungroup() %>%
  complete(month, Clade, fill=list(N=0,freq=0))

h3MonthDF <- left_join(h3MonthDF, colorDF, by='Clade')

# Creating H3 Rel. Det. Freq. plot
h3plt <- ggplot(h3MonthDF, aes(fill = Clade, y = freq, x = month)) + geom_area(color = "white") +
  scale_fill_manual(values = h3MonthDF$color) +
  scale_x_date(labels = date_format("%b. '%y"), breaks=date_breaks("1 month")) +
  scale_y_continuous(n.breaks = 10) +
  labs( x = "Time", y ="Relative Freq. of Detection", fill = "Clade") +
  guides(fill = guide_legend(nrow = 1)) +
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_line(colour = "gray90"),
    panel.grid.minor = element_line(colour = "gray90"),
    axis.text = element_text(size=axis_size, face="bold"),
    axis.text.x = element_text(angle=x_axis_angle,vjust=0.5),
    axis.title.x = element_blank(),
    #axis.title.x = element_text(vjust=-1.0),
    axis.title = element_text(size=axis_title_size, vjust = -0.35, face="bold"),
    # legend.title = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(size=axis_title_size, face="bold"),
    legend.text = element_text(size=axis_size),
    legend.box.background = element_rect(colour = "black"),

    plot.title = element_text(size = 25)
  )

#Saving H3 plot
png(filename="h3cladeRelFreq.png",units = "in", width = 15, height = 10, res = 600)
plot(h3plt)
dev.off()