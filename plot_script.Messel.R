library(readxl)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
raw <- read_excel(
  "toplot.xlsx",
  col_names = FALSE
)

categories <- c(
  "Coprolite",
  "Plants",
  "Seeds/Fruits",
  "Insects",
  "Trichoptera",
  "Fish",
  "Rhenanoperca",
  "Wood/branches"
)

current_year <- 0

out <- list()

for(i in 1:nrow(raw)){
  
  if(is.numeric(raw[[1]][i])){
    current_year <- raw[[1]][i]
  } else {
    quadrant <- raw[[1]][i]
    if(!is.na(quadrant) &&
       grepl("^Q", quadrant)){
      tmp <- data.frame(
        Year = current_year,
        Quadrant = quadrant,
        Category = categories,
        Count = as.numeric(unlist(raw[i,2:9]))
      )
      out[[length(out)+1]] <- tmp}}}

messel_long <- bind_rows(out)

messel_long

write_tsv(messel_long, "messel_long.tsv")

df <- read_excel(
  "messel_long.xlsx")



yearly <- df %>%
  group_by(Year) %>%
  summarise(Total = sum(Count))

ggplot(yearly,
       aes(Year, Total)) +
  geom_line(size=1) +
  geom_point(size=3) +
  theme_classic() +
  labs(
    x="Year",
    y="Total number of finds"
  )
ggsave("Total number of finds.pdf", plot = get_last_plot())


ggplot(df,
       aes(Year,
           Count,
           color=Quadrant)) +
  facet_wrap(~Category,  scales="free_y") +
  geom_line(size=1) +
  geom_point() +
  theme_bw() +
  labs(
    x="Year",
    y="Number of finds"
  )

ggsave("Dynamic of finds.pdf", plot = get_last_plot())


ggplot(df,
       aes(factor(Year),
           Count,
           fill=Category))+
  geom_col()+
  theme_classic()+
  labs(
    x="Year",
    y="Number of finds"
  )

ggsave("Proportion of finds.pdf", plot = get_last_plot())



ggplot(df,
       aes(factor(Year),
           Count,
           fill=Category))+
  geom_col(position="fill")+
  scale_y_continuous(labels=scales::percent)+
  theme_classic()+
  labs(
    x="Year",
    y="Relative abundance"
  )
ggsave("Relative Proportion of finds.pdf", plot = get_last_plot())



#ggplot(df,
#       aes(Year,
#           Category,
 #          fill=Count))+
 # geom_tile()+
#  scale_fill_viridis_c()+
#  theme_bw()



#ggplot(df,
 #      aes(Year,
  #         Count,
   #        fill=Category))+
  #geom_area()+
  #theme_classic()


#ggplot(df,
 #      aes(Year,
  #         Count))+
  #geom_line()+
  #geom_point()+
  #facet_wrap(~Category,
   #          scales="free_y")+
  #theme_bw()


#df2 <- df %>%
 # group_by(Year) %>%
  #mutate(
   # Percent=Count/sum(Count))

#ggplot(df2,
 #      aes(Year,
  #         Percent,
   #        color=Category))+
  #geom_line(size=1)+
  #scale_y_continuous(labels=scales::percent)+
  #theme_classic()