# PIB et niveau d'éducation dans l'UE (2014-2023)
# Antoine Côme, M1 S1, Introduction à la programmation (R)
# Données Eurostat à placer dans data/ : GDP.xlsx et "lvl education.xlsx"

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(stargazer)
library(plm)
library(lmtest)

GDP <- read_excel("data/GDP.xlsx", 
                  sheet = "Feuille 1",skip=8)
lvl_education <- read_excel("data/lvl education.xlsx", 
                            sheet = "Feuille 1",skip=10)
data_GDP <- subset(GDP, select = -c(3,5,7,9,11,13,15,17,19,21))
data_lvl_education <- subset(lvl_education, select = -c(3,5,7,9,11,13,15,17,19,21))
data_GDP <- data_GDP%>% filter(!grepl("Euro","TIME"))
data_lvl_education <- data_lvl_education%>% filter(!grepl("Euro","TIME"))
data_GDP <- data_GDP[-c(10, 11, 12, 13, 14, 15, 16, 1, 2, 3, 4, 5, 6, 7), ]
data_lvl_education <- data_lvl_education[-c(1, 2, 3, 4, 5, 6, 7, 8, 9), ]
data_GDP <- data_GDP[data_GDP$TIME != "GEO (Labels)", ]
data_GDP <- data_GDP %>% filter(!grepl("Euro", "TIME"))
data_lvl_education <- data_lvl_education%>% filter(!grepl("Euro","TIME"))
data_GDP <- data_GDP[data_GDP$TIME != "GEO (Labels)", ]
data_GDP <- data_GDP%>% slice(-1)
data_GDP <- data_GDP %>%
  mutate(across(`2014`:`2023`, as.numeric))
data_GDP <- pivot_longer(data_GDP, cols = "2014":"2023", names_to = "year",
                                         values_to = "total_GDP", values_drop_na = TRUE)
data_lvl_education <- data_lvl_education %>%
  mutate(across(`2014`:`2023`, as.numeric))
data_lvl_education <- pivot_longer(data_lvl_education, cols = "2014":"2023", names_to = "year",
                         values_to = "total_lvl_education", values_drop_na = TRUE)
data_GDP <- dplyr::rename(data_GDP, country = TIME)
data_lvl_education <- dplyr::rename(data_lvl_education, country = TIME)
data_GDP$year <- as.numeric(data_GDP$year)
data_lvl_education$year <- as.numeric(data_lvl_education$year)
data_GDP$total_GDP <- as.numeric(data_GDP$total_GDP)
data_lvl_education$total_lvl_education <- as.numeric(data_lvl_education$total_lvl_education)
data_joining <- inner_join(data_GDP, data_lvl_education, by = c("year" = "year", "country" = "country"))
data_joining <- data_joining %>%
  mutate(match_status = ifelse(is.na(total_lvl_education), "Not Matched", "Matched"))

         
         library(ggplot2)

         write.csv(data_joining, file = "dataset_GDP_lvl_of_education_rate_by_year_by_country.csv")

         data_GDP$total_GDP_millions <- data_GDP$total_GDP / 1e6
 
         if (!dir.exists("graph")) {
           dir.create("graph")
         }       
                 
  #Questions 8
         ggplot(data_GDP, aes(x = total_GDP_millions)) +
           geom_density(fill = "steelblue", alpha = 0.6) +
           labs(title = "Total GDP Distribution (in Trillions of euros)", x = "Total GDP (in Trillions of euros)", y = "Density") +
           scale_x_continuous(labels = scales::comma) + 
           theme_minimal(base_size = 15) +
           theme(
             plot.title = element_text(hjust = 0.5),
             axis.title.x = element_text(vjust = -0.5),
             axis.title.y = element_text(vjust = 2)
           )
         ggsave(filename = "graph/density_PIB.png", width = 8, height = 6)
#Questions 9
         ggplot(data_lvl_education, aes(x = total_lvl_education)) +
           geom_density(fill = "yellow", alpha = 0.6) +
           labs(title = "Total level of education distribution ", x = "Total level of education", y = "Density") +
           scale_x_continuous(labels = scales::comma) +  
           theme_minimal(base_size = 15) +
           theme(
             plot.title = element_text(hjust = 0.5),
             axis.title.x = element_text(vjust = -0.5),
             axis.title.y = element_text(vjust = 2)
           )
         ggsave(filename = "graph/density_education.png", width = 8, height = 6)
         
 #Questions 10

         mean_GDP <- mean(data_GDP$total_GDP, na.rm = TRUE)
         sd_GDP <- sd(data_GDP$total_GDP, na.rm = TRUE)
         min_GDP <- min(data_GDP$total_GDP, na.rm = TRUE)
         max_GDP <- max(data_GDP$total_GDP, na.rm = TRUE)
         

         mean_education <- mean(data_lvl_education$total_lvl_education, na.rm = TRUE)
         sd_education <- sd(data_lvl_education$total_lvl_education, na.rm = TRUE)
         min_education <- min(data_lvl_education$total_lvl_education, na.rm = TRUE)
         max_education <- max(data_lvl_education$total_lvl_education, na.rm = TRUE)

         summary_stats <- data.frame(
           Variable = c("Total GDP", "Total level of eduaction"),
           Moyenne = c(mean_GDP, mean_education),
           `Écart-type` = c(sd_GDP, sd_education),
           Minimum = c(min_GDP, min_education),
           Maximum = c(max_GDP, max_education)
         )

         library(knitr)
         kable(summary_stats, caption = "table of Summary Statistics for GDP and Education Level")
         
#Questions 11
         summary_by_country <- data_joining %>%
           group_by(country) %>%
           summarise(
             Mean_GDP = mean(total_GDP, na.rm = TRUE),
             SD_GDP = sd(total_GDP, na.rm = TRUE),
             Mean_Education = mean(total_lvl_education, na.rm = TRUE),
             SD_Education = sd(total_lvl_education, na.rm = TRUE)
           )
         
      
        kable(summary_by_country, caption = "Table of Summary Statistics by Country for GDP and Education Level")
         
#Questions 12
         avg_GDP_per_year <- data_joining %>%
           group_by(year) %>%
           summarise(mean_GDP = mean(total_GDP, na.rm = TRUE))
         p1 <- ggplot(avg_GDP_per_year, aes(x = year, y = mean_GDP)) +
           geom_line(color = "blue", size = 1.2) +
           labs(title = "Average GDP Total per Year", x = "Year", y = "Average GDP in millions of euros") +
           theme_minimal(base_size = 15) +
           theme(
             plot.title = element_text(hjust = 0.5),
             axis.title.x = element_text(vjust = -0.5),
             axis.title.y = element_text(vjust = 1.5)
           )
         print(p1)
         
         avg_education_per_year <- data_joining %>%
           group_by(year) %>%
           summarise(mean_education = mean(total_lvl_education, na.rm = TRUE))
         p2 <- ggplot(avg_education_per_year, aes(x = year, y = mean_education)) +
           geom_line(color = "yellow", size = 1.2) +
           labs(title = "Average level of education total per year", x = "Year", y = "Average level of education") +
           theme_minimal(base_size = 15) +
           theme(
             plot.title = element_text(hjust = 0.5),
             axis.title.x = element_text(vjust = -0.5),
             axis.title.y = element_text(vjust = 1.5)
           )
         print(p2)

         ggsave(filename = "graph/average_GDP_evolution.png", plot = p1, width = 8, height = 6)
         ggsave(filename = "graph/average_education_evolution.png", plot = p2, width = 8, height = 6)

         #Questions 13
         data_france <- data_joining %>%
           filter(country == "France")

         p1_france <- ggplot(data_france, aes(x = year, y = total_GDP)) +
           geom_line(color = "blue", size = 1.2) +
           labs(title = "Evolution of GDP for France", x = "Year", y = "Total GDP") +
           theme_minimal(base_size = 15) +
           theme(plot.title = element_text(hjust = 0.5))

         p2_france <- ggplot(data_france, aes(x = year, y = total_lvl_education)) +
           geom_line(color = "yellow", size = 1.2) +
           labs(title = "Evolution of level of education for France", x = "Year", y = "Total level of education") +
           theme_minimal(base_size = 15) +
           theme(plot.title = element_text(hjust = 0.5))

         print(p1_france)
         print(p2_france)

         data_suède <- data_joining %>%
           filter(country == "Suède")

         p1_suède <- ggplot(data_suède, aes(x = year, y = total_GDP)) +
           geom_line(color = "blue", size = 1.2) +
           labs(title = "Evolution of GDP for Sweden", x = "Year", y = "Total GDP") +
           theme_minimal(base_size = 15) +
           theme(plot.title = element_text(hjust = 0.5))

         p2_suède <- ggplot(data_suède, aes(x = year, y = total_lvl_education)) +
           geom_line(color = "yellow", size = 1.2) +
           labs(title = "Evolution of level of education for Sweden", x = "Year", y = "Total level of education") +
           theme_minimal(base_size = 15) +
           theme(plot.title = element_text(hjust = 0.5))

         print(p1_suède)
         print(p2_suède)

         #Questions 14
         change_GDP <- data_joining %>%
           group_by(country) %>%
           summarise(change_in_GDP = total_GDP[year == max(year)] - total_GDP[year == min(year)]) %>%
           arrange(desc(change_in_GDP)) 

         change_education <- data_joining %>%
           group_by(country) %>%
           summarise(change_in_education = total_lvl_education[year == max(year)] - total_lvl_education[year == min(year)]) %>%
           arrange(desc(change_in_education))  

         p1 <- ggplot(change_GDP, aes(x = reorder(country, change_in_GDP), y = change_in_GDP)) +
           geom_bar(stat = "identity", fill = "blue") +
           coord_flip() + 
           labs(title = "Change in GDP between the first and last year", x = "Countries", y = "Change in GDP") +
           theme_minimal(base_size = 12)
         p2 <- ggplot(change_education, aes(x = reorder(country, change_in_education), y = change_in_education)) +
           geom_bar(stat = "identity", fill = "yellow") +
           coord_flip() + 
           labs(title = "Change in level of education between the first and last year", x = "Countries", y = "Change in level of education") +
           theme_minimal(base_size = 12)
         library(patchwork)
         combined_plot <- p1 + p2 + plot_layout(ncol = 2)
         print(combined_plot)

         ggsave(filename = "graph/change_GDP_education_comparison_patchwork.png", plot = combined_plot, width = 12, height = 6)

         #Questions 15
         filtered_data <- data_joining %>%
           filter(!is.na(total_GDP) & !is.na(total_lvl_education))

         scatter_plot <- ggplot(filtered_data, aes(x = total_GDP, y = total_lvl_education)) +
           geom_jitter(color = "darkblue", alpha = 0.5, size = 1, width = 0.1, height = 0.1) + 
           geom_smooth(method = "lm", color = "red", size = 1.2, se = FALSE) + 
           labs(title = "Relationship between Education Level and Total GDP (Logarithmic Scale)", 
                x = "Total GDP (logarithmic)", 
                y = "Total level of education (%)") +

           scale_x_log10(limits = c(10000, max(filtered_data$total_GDP) * 1.5), 
                         labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
           
           theme_minimal(base_size = 15) + 
           theme(
             plot.title = element_text(hjust = 0.5, face = "bold", size = 16), 
             axis.title.x = element_text(vjust = -0.5, size = 14),
             axis.title.y = element_text(vjust = 1.5, size = 14),
             axis.text = element_text(size = 12) 
           )

         print(scatter_plot)
         ggsave(filename = "graph/relationship_GDP_education_scatter.png", plot = scatter_plot, width = 12, height = 6)
        
          #Questions 16

         filtered_data <- data_joining %>%
           filter(!is.na(total_GDP) & !is.na(total_lvl_education))

         scatter_plot_quadratic_log <- ggplot(filtered_data, aes(x = total_GDP, y = total_lvl_education)) +
           geom_point(color = "darkblue", alpha = 0.6, size = 1) + 
           geom_smooth(method = "lm", formula = y ~ poly(log(x), 2), color = "green", size = 1.5, se = FALSE) +
           labs(title = "Relationship between Education Level and Total GDP (Log) with Quadratic Adjustment", 
                x = "Total GDPl (logarithmic)", 
                y = "Total level of education (%)") +

           scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) +
           
           theme_minimal(base_size = 15) + 
           theme(
             plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
             axis.title.x = element_text(vjust = -0.5, size = 14), 
             axis.title.y = element_text(vjust = 1.5, size = 14),
             axis.text = element_text(size = 12) 
           )

         print(scatter_plot_quadratic_log)
         ggsave(filename = "graph/scatter_plot_quadratic_GDP_education_log.png", 
                plot = scatter_plot_quadratic_log, 
                width = 12, height = 6)
          
         #Quesstion 17

         combined_data <- data_joining %>%
           dplyr::arrange(country, year) %>%
           dplyr::group_by(country) %>%
           dplyr::mutate(
             yearly_change_GDP = total_GDP - dplyr::lag(total_GDP),  
             yearly_change_lvl_education = total_lvl_education - dplyr::lag(total_lvl_education) 
           ) %>%
           dplyr::ungroup() %>%
           filter(!is.na(yearly_change_GDP) & !is.na(yearly_change_lvl_education)) 

         scatter_plot_variation_inverted <- ggplot(combined_data, aes(x = yearly_change_GDP, y = yearly_change_lvl_education)) +
           geom_point(alpha = 0.6, color = "darkblue", size = 1) + 
           geom_smooth(method = "lm", color = "red", se = TRUE) + 
           labs(title = "Relationship between Changes in GDP and Education Level (Logarithmic)",
                x = "Change in GDP Total (million, logarithmic scale)",
                y = "Variation in the level of education") +
           
           scale_x_log10(labels = function(x) format(x, big.mark = ",", scientific = FALSE)) + 
           
           theme_minimal() + 
           theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())

         print(scatter_plot_variation_inverted)

         ggsave(filename = "graph/scatterplot_education_GDP_variations_log_inverted.png", 
                plot = scatter_plot_variation_inverted, 
                width = 10, height = 6)
         
         #Question 18

         combined_data <- combined_data %>%
           mutate(log_total_GDP = log(total_GDP), log_total_lvl_education = log(total_lvl_education))

         regression_model <- lm(log_total_lvl_education ~ log_total_GDP, data = combined_data)

         stargazer(regression_model, type = "text", 
                   title = "Log-Log Regression of Education Level on Total GDP",
                   dep.var.labels = "Log(Education Level)",
                   covariate.labels = "Log(Total GDP)",
                   notes = "Note: *p<0.1; **p<0.05; ***p<0.01",
                   header = FALSE)

         
#Questions 19

         combined_data <- combined_data %>%
           mutate(log_total_GDP = log(total_GDP), log_total_lvl_education = log(total_lvl_education))

         regression_model_simple <- lm(log_total_GDP ~ log_total_lvl_education, data = combined_data)

         panel_data <- pdata.frame(combined_data, index = "country")
         regression_model_fixed_effects <- plm(log_total_GDP ~ log_total_lvl_education, data = panel_data, model = "within")

         stargazer(regression_model_simple, regression_model_fixed_effects, type = "text",
                   title = "Comparison of Log-Log Regressions (Simple and Country Fixed Effects)",
                   column.labels = c("Simple Regression", "Country Fixed Effects"),
                   dep.var.labels = "Log(Total GDP)",
                   covariate.labels = "Log(Education Level)",
                   notes = "Note: *p<0.1; **p<0.05; ***p<0.01",
                   header = FALSE)
         

         
         #Questions 20
      

         regression_model_simple <- lm(log_total_GDP ~ log_total_lvl_education, data = combined_data)

         panel_data <- pdata.frame(combined_data, index = "country")
         regression_model_fixed_country <- plm(log_total_GDP ~ log_total_lvl_education, data = panel_data, model = "within")

         panel_data_year <- pdata.frame(combined_data, index = c("country", "year"))
         regression_model_fixed_country_year <- plm(log_total_GDP ~ log_total_lvl_education, data = panel_data_year, model = "within", effect = "twoways")

         summary_fixed_country <- coeftest(regression_model_fixed_country)
         summary_fixed_country_year <- coeftest(regression_model_fixed_country_year)

         stargazer(regression_model_simple, summary_fixed_country, summary_fixed_country_year, type = "text",
                   title = "Comparison of Log-Log Regressions (Simple, Country Fixed Effects, and Country & Year Fixed Effects)",
                   column.labels = c("Simple Regression", "Country Fixed Effects", "Country & Year Fixed Effects"),
                   dep.var.labels = "Log(Total GDP)",
                   covariate.labels = "Log(Education Level)",
                   notes = "Note: *p<0.1; **p<0.05; ***p<0.01",
                   header = FALSE)

         