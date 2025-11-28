df <- read.csv("BAdatasett.csv")
#laster inn dataarket
View(df)
str(df)
df <- read.csv("BAdatasett.csv")
#naming correctly and removing unreadable signs
colnames(df)[colnames(df) == "årstall"] <- "arstall"

df$arstall

install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")

#changing language to english
library("ggplot2")
library("dplyr")
library("tidyr")
colnames(df)[colnames(df) == "arstall"] <- "year"

names(df)[1] <- "year"
names(df)
str(df)


names(df)[1] <- "year"

#lager en summary av numerisk total av begge indexene Q1 og Q2 og så indexen
library(dplyr)

df <- df %>%
  mutate(
    Q1 = fiende + provokasjon + aggresjon + trussel + beredskap,
    Q2 = samarbeid + naboskap + handel + kulturutveksling + dialog,
    SI = Q1 / Q2
  )

View(df)
summary(df$Q1)
summary(df$Q2)
summary(df$SI)


#tester ut forskjellige diagrammer
library(ggplot2)

ggplot(df, aes(x = year, y = SI)) +
  geom_line() +
  geom_point() +
  geom_vline(xintercept = 2014, linetype = "dashed") +
  geom_vline(xintercept = 2022, linetype = "dashed") +
  scale_x_continuous(breaks = df$year) +
  labs(
    title = "Securitization Index (Q1/Q2) in Norwegian media, 2014-2024",
    x = "Year",
    y = "Securitization Index (Q1/Q2)"
  ) +
  theme_minimal()

df <- read.csv("BAdatasett.csv")
names(df)[1] <- "year"

library(dplyr)

df <- df %>%
  mutate(
    Q1 = fiende + provokasjon + aggresjon + trussel + beredskap,
    Q2 = samarbeid + naboskap + handel + kulturutveksling + dialog,
    SI = Q1 / Q2
  )


library(ggplot2)

ggplot(df, aes(x = year, y = hostile_share)) +
  geom_line() +
  geom_point() +
  geom_vline(xintercept = 2014, linetype = "dashed") +
  geom_vline(xintercept = 2022, linetype = "dashed") +
  scale_x_continuous(breaks = df$year) +
  labs(
    title = "Share of hostile words in coverage of Russia",
    x = "Year",
    y = "Share of hostile words (Q1 / (Q1 + Q2))"
  ) +
  theme_minimal()

colnames(df)

library(dplyr)

df <- df %>%
  mutate(
    Q1 = fiende + provokasjon + aggresjon + trussel + beredskap,
    Q2 = samarbeid + naboskap + handel + kulturutveksling + dialog,
    hostile_share = Q1 / (Q1 + Q2)
  )


head(df)
df$hostile_share


df$Q1
df$Q2



library(ggplot2)

ggplot(df, aes(x = year, y = hostile_share)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Share of hostile words in coverage of Russia",
    x = "Year",
    y = "Share of hostile words"
  ) +
  theme_minimal()


df_heat <- df %>%
  select(year, Q1, Q2) %>%
  pivot_longer(cols = c(Q1, Q2),
               names_to = "category",
               values_to = "count")

ggplot(df_heat, aes(x = year, y = category, fill = count)) +
  geom_tile() +
  labs(
    title = "Intensity of hostile (Q1) and cooperative (Q2) vocabulary over time",
    x = "Year",
    y = "Category"
  ) +
  theme_minimal()

library(tidyr)

df_heat <- df %>%
  select(year, Q1, Q2) %>%
  pivot_longer(
    cols = c(Q1, Q2),
    names_to = "category",
    values_to = "count"
  )


#endrer sotlpe bruk
library(ggplot2)

ggplot(df_heat, aes(x = factor(year), y = category, fill = count)) +
  geom_tile() +
  labs(
    title = "Intensity of hostile (Q1) and cooperative (Q2) vocabulary over time",
    x = "Year",
    y = "Category"
  ) +
  theme_minimal()

library(ggplot2)

ggplot(df, aes(x = factor(year), y = SI)) +
  geom_col() +
  geom_text(aes(label = round(SI, 2)), vjust = -0.3, size = 3) +
  labs(
    title = "Securitization Index (Q1/Q2) by year",
    x = "Year",
    y = "Securitization Index (Q1/Q2)"
  ) +
  theme_minimal()

library(ggplot2)

p_SI <- ggplot(df, aes(x = factor(year), y = SI)) +
  geom_col(fill = "#2E86AB", width = 0.7) +
  geom_text(aes(label = round(SI, 2)),
            vjust = -0.3,
            size = 4,
            fontface = "bold",
            color = "#2E2E2E") +
  labs(
    title = "Securitization Index (Q1/Q2) by Year",
    subtitle = "Higher values indicate stronger threat-focused language in media coverage",
    x = "Year",
    y = "Securitization Index"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12),
    axis.title.y = element_text(face = "bold"),
    axis.title.x = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(df$SI) * 1.15)

p_SI


ggsave("SecuritizationIndex.pdf", p_SI,
       width = 8, height = 5)


library(ggplot2)

p_SI <- ggplot(df, aes(x = factor(year), y = SI)) +
  geom_col(fill = "#2E86AB", width = 0.7) +
  geom_text(
    aes(label = round(SI, 2)),
    vjust = -0.3,
    size = 4,
    fontface = "bold",
    color = "#2E2E2E"
  ) +
  

  geom_vline(xintercept = which(df$year == 2014), 
             linetype = "dashed", color = "red", linewidth = 0.7) +
  geom_vline(xintercept = which(df$year == 2022), 
             linetype = "dashed", color = "red", linewidth = 0.7) +
  

  annotate("text", x = which(df$year == 2014), y = max(df$SI)*1.1,
           label = "2014: Crimea", color = "red",
           
           #legger inn lnjer for 2014 og 2022 for krim og fullskala invasjon
           
           library(ggplot2)
           
           p_SI <- ggplot(df, aes(x = factor(year), y = SI)) +
             geom_col(fill = "#2E86AB", width = 0.7) +
             geom_text(
               aes(label = round(SI, 2)),
               vjust = -0.3,
               size = 4,
               fontface = "bold",
               color = "#2E2E2E"
             ) +
             

             geom_vline(xintercept = which(df$year == 2014), 
                        linetype = "dashed", color = "red", linewidth = 0.7) +
             geom_vline(xintercept = which(df$year == 2022), 
                        linetype = "dashed", color = "red", linewidth = 0.7) +
      
             annotate("text", x = which(df$year == 2014), y = max(df$SI)*1.1,
                      label = "2014: Crimea", color = "red", size = 4, fontface = "bold", angle = 90, vjust = -0.5) +
             annotate("text", x = which(df$year == 2022), y = max(df$SI)*1.1,
                      label = "2022: Full-scale invasion", color = "red", size = 4, fontface = "bold", angle = 90, vjust = -0.5) +
             
             labs(
               title = "Securitization Index (Q1/Q2) by Year",
               subtitle = "Vertical red lines show key geopolitical turning points (2014, 2022)",
               x = "Year",
               y = "Securitization Index"
             ) +
             
             theme_minimal(base_size = 14) +
             theme(
               plot.title = element_text(face = "bold", size = 16),
               plot.subtitle = element_text(size = 12),
               axis.title.y = element_text(face = "bold"),
               axis.title.x = element_text(face = "bold"),
               panel.grid.major.x = element_blank(),
               panel.grid.minor = element_blank()
             ) +
             ylim(0, max(df$SI) * 1.20)
           
           p_SI
           
           
           ggsave("SecuritizationIndex_annotated.pdf", p_SI,
                  width = 10, height = 6
                  )
           
           
           getwd()
           
           #extending the top to avoid cutoff words, 
           
           p_SI <- ggplot(df, aes(x = factor(year), y = SI)) +
             geom_col(fill = "#2E86AB", width = 0.7) +
             geom_text(
               aes(label = round(SI, 2)),
               vjust = -0.3,
               size = 4,
               fontface = "bold",
               color = "#2E2E2E"
             ) +
             geom_vline(
               xintercept = which(df$year == 2014),
               linetype = "dashed",
               color = "red",
               linewidth = 0.7
             ) +
             geom_vline(
               xintercept = which(df$year == 2022),
               linetype = "dashed",
               color = "red",
               linewidth = 0.7
             ) +
             annotate(
               "text",
               x = which(df$year == 2014),
               y = max(df$SI) * 1.1,
               label = "2014: Crimea",
               color = "red",
               size = 4,
               fontface = "bold",
               angle = 90,
               vjust = -0.5
             ) +
             annotate(
               "text",
               x = which(df$year == 2022),
               y = max(df$SI) * 1.1,
               label = "2022: Full-scale invasion",
               color = "red",
               size = 4,
               fontface = "bold",
               angle = 90,
               vjust = -0.5
             ) +
             labs(
               title = "Securitization Index (Q1/Q2) by Year",
               subtitle = "Vertical lines mark key geopolitical turning points",
               x = "Year",
               y = "Securitization Index"
             ) +
             theme_minimal(base_size = 14) +
             theme(
               plot.title = element_text(face = "bold", size = 16),
               plot.subtitle = element_text(size = 12),
               axis.title.y = element_text(face = "bold"),
               axis.title.x = element_text(face = "bold"),
               panel.grid.major.x = element_blank(),
               panel.grid.minor = element_blank(),
               plot.margin = margin(t = 25, r = 15, b = 15, l = 15)  # MER LUFT RUNDT
             ) +
             ylim(0, max(df$SI) * 1.25) +     # MER PLASS PÅ TOPPEN
             coord_cartesian(clip = "off")    # IKKE KLIPP TEKSTEN
           
           p_SI
           
           #saving pdf again
           
           setwd("C:/BAdatasett")  # eller mappa di
           ggsave("SecuritizationIndex_ny.pdf", p_SI,
                  width = 10, height = 6)
           
           #testing the graph with inferational grounds, not really relevant 
           #since model is descriptive
           df_no_outliers <- df %>% filter(!(year %in% c(2014, 2022)))
           
           cor.test(df_no_outliers$year, df_no_outliers$hostile_share,
                    method = "spearman")
           
           library(dplyr)

           df_no_outliers <- df %>% 
             filter(!(year %in% c(2014, 2022)))
           
           
           df_no_outliers <- df %>% filter(!(year %in% c(2014, 2022)))
           
           cor.test(df_no_outliers$year, df_no_outliers$hostile_share,
                    method = "spearman")
           #regresjonstest
           model <- lm(SI ~ year, data = df)
           summary(model)
           
           #decided to make a separate visualization for just q1 and q2 so
           #think that could be relevant because just the index seems a bit 
           #premature 
           
           # Q1-Q2 Line Plot
           library(ggplot2)
           library(dplyr)
           
           df$Q1 <- df$fiende + df$provokasjon + df$aggresjon + df$trussel + df$beredskap
           df$Q2 <- df$samarbeid + df$naboskap + df$handel + df$kulturutveksling + df$dialog
           
           p_Q1_Q2 <- ggplot(df, aes(x = year)) +
             geom_line(aes(y = Q1, color = "Hostile (Q1)"), size = 1.3) +
             geom_line(aes(y = Q2, color = "Cooperative (Q2)"), size = 1.3) +
             geom_vline(xintercept = 2014, linetype = "dashed", color = "red") +
             geom_vline(xintercept = 2022, linetype = "dashed", color = "red") +
             annotate("text", x = 2014, y = max(df$Q1)*0.95, label = "Crimea 2014", angle = 90, hjust = -0.2, color = "red") +
             annotate("text", x = 2022, y = max(df$Q1)*0.95, label = "Invasion 2022", angle = 90, hjust = -0.2, color = "red") +
             labs(
               title = "Development of Q1 and Q2 Vocabulary (2014–2024)",
               x = "Year",
               y = "Word Count",
               color = "Category"
             ) +
             theme_minimal(base_size = 14)
           
           p_Q1_Q2
           
           
           #top is cutoff and looks abit clunky, extending it and extending 
           #the y-axis
           
           
           library(ggplot2)
           library(dplyr)
           
      
           df$Q1 <- df$fiende + df$provokasjon + df$aggresjon + df$trussel + df$beredskap
           df$Q2 <- df$samarbeid + df$naboskap + df$handel + df$kulturutveksling + df$dialog
           
    
           y_max <- max(df$Q1, df$Q2) * 1.15   # 15% padding top
           
           p_Q1_Q2 <- ggplot(df, aes(x = year)) +
             geom_line(aes(y = Q1, color = "Hostile (Q1)"), size = 1.4) +
             geom_line(aes(y = Q2, color = "Cooperative (Q2)"), size = 1.4) +
             
          
             geom_vline(xintercept = 2014, linetype = "dashed", color = "red", linewidth = 0.7) +
             geom_vline(xintercept = 2022, linetype = "dashed", color = "red", linewidth = 0.7) +
             
             annotate("text", x = 2014, y = y_max * 0.95,
                      label = "2014: Crimea", angle = 90, hjust = -0.1,
                      color = "red", size = 4) +
             annotate("text", x = 2022, y = y_max * 0.95,
                      label = "2022: Full-scale invasion", angle = 90, hjust = -0.1,
                      color = "red", size = 4) +
            
             labs(
               title = "Development of Hostile (Q1) and Cooperative (Q2) Vocabulary, 2014–2024",
               x = "Year",
               y = "Word Count",
               color = "Category"
             ) +
             scale_y_continuous(limits = c(0, y_max)) +
             theme_minimal(base_size = 14) +
             theme(
               plot.margin = margin(t = 20, r = 20, b = 20, l = 20),  # wider margins
               plot.title = element_text(face = "bold", size = 16, margin = margin(b = 10)),
               legend.position = "top"
             )
           
           p_Q1_Q2
           
           
           
           #top is still cutoff, trying to find the issue, cant really exten
           #the y more
           
           
           library(ggplot2)
           library(dplyr)
           
     
           df$Q1 <- df$fiende + df$provokasjon + df$aggresjon + df$trussel + df$beredskap
           df$Q2 <- df$samarbeid + df$naboskap + df$handel + df$kulturutveksling + df$dialog
           
        
           y_max <- max(df$Q1, df$Q2) * 1.40
           
           p_Q1_Q2 <- ggplot(df, aes(x = year)) +
             geom_line(aes(y = Q1, color = "Hostile (Q1)"), size = 1.4) +
             geom_line(aes(y = Q2, color = "Cooperative (Q2)"), size = 1.4) +
             
             geom_vline(xintercept = 2014, linetype = "dashed", color = "red", linewidth = 0.7) +
             geom_vline(xintercept = 2022, linetype = "dashed", color = "red", linewidth = 0.7) +
        
             annotate("text", x = 2014, y = y_max * 0.80,
                      label = "2014: Crimea",
                      angle = 90, hjust = -0.2, color = "red", size = 4) +
             annotate("text", x = 2022, y = y_max * 0.80,
                      label = "2022: Full-scale invasion",
                      angle = 90, hjust = -0.2, color = "red", size = 4) +
             
             labs(
               title = "Development of Hostile (Q1) and Cooperative (Q2) Vocabulary, 2014–2024",
               x = "Year",
               y = "Word Count",
               color = "Category"
             ) +
             scale_y_continuous(limits = c(0, y_max)) +
             theme_minimal(base_size = 14) +
             theme(
               plot.margin = margin(t = 40, r = 40, b = 40, l = 40),  # huge top margin
               plot.title = element_text(face = "bold", size = 16, margin = margin(b = 12)),
               legend.position = "top"
             )
           
       
           p_Q1_Q2
           
           
           ggsave("Q1_Q2_plot_fixed.pdf", p_Q1_Q2,
                  width = 12, height = 8, units = "in", dpi = 300,
                  device = cairo_pdf)
           
           #realized rstudio might cutoff the plot viewer so last part was
           #irrelevant. 
           
           #checked the graph, removing the words and keeping the years because
           #the years are already well explained as outliers
           
           p_Q1_Q2 <- ggplot(df, aes(x = year)) +
             geom_line(aes(y = Q1, color = "Hostile (Q1)"), size = 1.4) +
             geom_line(aes(y = Q2, color = "Cooperative (Q2)"), size = 1.4) +
             
         
             geom_vline(xintercept = 2014, linetype = "dashed", color = "red") +
             geom_vline(xintercept = 2022, linetype = "dashed", color = "red") +
            s
             
             labs(
               title = "Hostile (Q1) and Cooperative (Q2) Vocabulary, 2014–2024",
               x = "Year",
               y = "Word Count",
               color = "Category"
             ) +
             theme_minimal(base_size = 14)
           
           p_Q1_Q2
           
           
           p_Q1_Q2 <- ggplot(df, aes(x = year)) +
             geom_line(aes(y = Q1, color = "Hostile (Q1)"), size = 1.4) +
             geom_line(aes(y = Q2, color = "Cooperative (Q2)"), size = 1.4) +
             
             # Vertical event lines
             geom_vline(xintercept = 2014, linetype = "dashed", color = "red") +
             geom_vline(xintercept = 2022, linetype = "dashed", color = "red") +
             
             # Small year labels at bottom (won't be cut off)
             annotate("text", x = 2014, y = 0, label = "2014",
                      vjust = -0.5, color = "red", size = 4) +
             annotate("text", x = 2022, y = 0, label = "2022",
                      vjust = -0.5, color = "red", size = 4) +
             
             labs(
               title = "Hostile (Q1) and Cooperative (Q2) Vocabulary, 2014–2024",
               x = "Year",
               y = "Word Count",
               color = "Category"
             ) +
             theme_minimal(base_size = 14)
           
           p_Q1_Q2
           
           
           ggsave(
             filename = "Q1_Q2_plot.pdf",
             plot = p_Q1_Q2,
             width = 10,       #
             height = 6,
             units = "in",
             dpi = 300
           )
           
           
           getwd()
           
           ggsave(
             filename = "Q1_Q2_plot.pdf",
             plot = p_Q1_Q2)
           
           getwd()

           
           #summerizuomg q1 and q2 for datapresentation
           total_Q1 <- df %>% select(fiende, provokasjon, aggresjon, trussel, beredskap) %>% 
             summarise(across(everything(), sum)) %>% rowSums()
           
           total_Q2 <- df %>% select(samarbeid, naboskap, handel, kulturutveksling, dialog) %>% 
             summarise(across(everything(), sum)) %>% rowSums()
           
           total_Q1
           total_Q2
           
           
