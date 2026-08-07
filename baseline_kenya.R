library(plyr)
library(dplyr)
Sys.setenv(LANG = "en")
library(ggplot2)
library(tidyr)
library(tidyverse)
library(psych)
library(plotly)
library(grid)
library(REdaS)
library(corrplot)
library(lattice)
library(reshape2)
library(caret)
library(vegan)
library(Hmisc)
library(diffdf)
library(gtsummary)
library(arsenal)
library(GGally)
library(ggridges)
library(rcompanion)
library(pheatmap)
library(ggridges)
library(ggbrace)
library(ggpubr)
library(igraph)
library(patchwork)
library(gridExtra)

#install.packages("jaccard")
#if (!requireNamespace("BiocManager", quietly = TRUE))
#install.packages("BiocManager")
#BiocManager::install("qvalue")
####Adolescent analysis####
#load the grams per day intake of adolescents
ado<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/grams_per_day_20251015_1542_adolescent_kenya.csv")
ado_week<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/freq_per_week_20251108_1449_adolescent_kenya.csv")
socio<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/socio_demographic_adolescent.csv")
ado<-ado%>%mutate(potatoes_group_day= potatoes_day+pan_fried_potatoes_day+sweet_potatoes_day+sweet_potatoes_bio_day)


#store variables not used for pca in a separate data frame
nonpca<-ado[,c(1,111,113,168:225)]
nonpca<-nonpca%>%replace(is.na(.),0)
summary(socio$mother_age)
plotNormalHistogram(socio$mother_age,prob = "TRUE")
#store variables used ofr PCA in one data frame
pca<-ado[,c(1,5:167)]


####Checking if the data is fit for linear PCA####

#check which variables might not be eligible for PCA due to zero or NA variance 
pca<-pca%>%replace(is.na(.),0) #first replace NA with zero in all the columns
which(apply(pca[,c(-1)], 2, var, na.rm=T)==0) 

#remove columns with zero 0r NA variance
pca<-pca[,c(-12,-13,-28,-29,-49,-95,-118,-154)]

#First create a correlation matrix to perform kaiser-meyer-oolkin test and bartlett test of sphericity
cor_matrix<-cor(pca[,c(-1)],use = "pairwise.complete.obs")

#Eligibility test for PCA 
KMO(pca[,c(-1)]) #This test is not working because the matrix has determinant zero 
cortest.bartlett(cor_matrix_clean,n=nrow(pca))

##We need to filter out highly correlated food items to deal with this problem
high_cor <- findCorrelation(cor_matrix, cutoff = 0.95)#store values of highly correlated variables in a vector
if (length(high_cor) > 0) {
  pca_reduced <- pca[, -1][, -high_cor] #remove those variables to create a sub data frame
} else {
  pca_reduced <- pca[, -1]
}

#create a new correlation matrix after removing the highly correlated variables
cor_matrix_clean<-cor(pca_reduced, use = "pairwise.complete.obs")

#create a visualization to see highly correlated variables (this is optional, just for personal information)
cor_melt <- melt(cor_matrix)# Melt for ggplot

# Plot only high correlations
high_cor_plot <- cor_melt[abs(cor_melt$value) > 0.9 & cor_melt$value != 1, ]

ggplot(high_cor_plot, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", 
                       midpoint = 0, limits = c(-1, 1)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 6),
        axis.text.y = element_text(size = 6)) +
  labs(title = "High Correlations (|r| > 0.9)",
       x = "", y = "", fill = "Correlation")

#Now perform the eligibility tests for PCA again 
KMO(pca_reduced) #test of sampling adequacy
cortest.bartlett(cor_matrix_clean, n= nrow(pca_reduced)) #check if identity matrix and correlation matrix are different


#calculation of diversity indices 
pca<-pca%>%mutate(total_grams_per_day = rowSums(pca[,-1], na.rm = T))
pca_wi<-pca

pca_wi[,2:156]<-pca[,2:156]/pca$total_grams_per_day

pca_wi<-pca_wi%>% mutate(simpson= 1 - rowSums(pca_wi[,2:156]^2, na.rm = T))
pca_wi<-pca_wi%>% mutate(entropy= rowSums(pca_wi[,2:156]*log(1/pca_wi[,2:156]), na.rm = T))

mean(pca_wi$simpson)

#######

#calculate food variety scode
fvs<-ado[,c(1,5:167)]

fvs[, 2:156] <- ifelse(fvs[, 2:156] > 0, 1, 0)
fvs<-fvs%>%mutate(food_variety_score= rowSums(fvs[,2:156], na.rm = T))

#calcualte dietary diversity score
#We will first create food groups a per FAO guidelines to calculate dietary diversity score 
#based on weekly frequency data

ado_dds<-ado_week[,c(1,5,6,7:151,161,177,167,183)]

ado_dds[,c(2:152)]<-ado_dds[,c(2:152)]/7
ado_dds<-ado_dds%>%mutate(starchy_staples = case_when(rye_multigrain_bread_week>=1|
                                                      whole_grain_bread_buns_week>=1|
                                                      white_wheat_bread_buns_week>=1|
                                                      crispbread_week>=1|
                                                      crisp_week>=1|
                                                      muesli_cereals_week>=1|
                                                      hot_cereal_porridge_week>=1|
                                                      cold_porridge_week>=1|
                                                      muesli_cereals_week>=1|
                                                      other_grains_week>=1|
                                                      arrowroot_week>=1|
                                                      cassava_week>=1|
                                                      plantain_week>=1|
                                                      maize_grilled_week>=1|
                                                      maize_dough_week>=1|
                                                      sweet_potatoes_week>=1|
                                                      sweet_potatoes_bio_week>=1|
                                                      pasta_noodles_macaroni_week>=1|
                                                      potatoes_week>=1~1,
                                                      TRUE ~ 0),
                          dark_green_leafy_vegetables=case_when(pumpkin_leaves_week>=1|
                                                                spider_plant_week>=1|
                                                                leaves_spinach_week>=1|
                                                                swiss_chard_leaves_week>=1|
                                                                vine_spinach_week>=1|
                                                                amaranth_week>=1|
                                                                cowpea_leaves_week>=1|
                                                                jute_mallow_week>=1|
                                                                kale_week>=1|
                                                                kale_ethiopian_week>=1|
                                                                sweet_potato_leaves_week>=1|
                                                                baobab_leaves_week>=1|
                                                                cassava_leaves_week>=1~1,
                                                                TRUE~0),
                          vit_A_fruits_vegetables=case_when(total_palmnutoil_veg_week>=1|
                                                            total_palmnutoil_meat_week>=1|
                                                            carrots_week>=1|
                                                            cooked_white_cabbage_week>=1|
                                                            pumpkin_squash_week>=1~1,
                                                            TRUE~0),
                          other_fruits_vegetables=case_when(beans_week>=1|
                                                            lettuce_endive_week>=1|
                                                            egg_plant_week>=1|
                                                            cucumber_week>=1|
                                                            onion_cooked_week>=1|
                                                            garlic_cooked_week>=1|
                                                            tomatoes_week>=1|
                                                            water_melon_week>=1|
                                                            avocado_week>=1|
                                                            apple_pear_fresh_week>=1|
                                                            zambarau_week>=1|
                                                            pomegranate_week>=1|
                                                            thorny_melon_week>=1|
                                                            strawberries_cherries_week>=1|
                                                            strawberry_raw_week>=1|
                                                            tree_tomato_week>=1|
                                                            peppers_week>=1|
                                                            loquat_week>=1|
                                                            passion_fresh_week>=1|
                                                            jute_mallow_week>=1|
                                                            guava_week>=1|
                                                            orange_week>=1|
                                                            tree_tomato_week>=1|
                                                            jack_week>=1|
                                                            banana_week>=1|
                                                            plum_week>=1|
                                                            berries_week>=1|
                                                            grapes_week>=1|
                                                            tamarind_week>=1|
                                                            pineapple_week>=1|
                                                            baobab_week>=1|
                                                            custard_apple_week>=1|
                                                            date_dried_week>=1|
                                                            date_raw_week>=1|
                                                            doumpalm_week>=1|
                                                            dried_fruit_week>=1~1,
                                                            TRUE~0),
                          organ_meat=case_when(organ_week>=1|
                                              liverwurst_week>=1~1,
                                              TRUE~0),
                          meat_and_fish=case_when(beef_week>=1|
                                                  poultry_week>=1|
                                                  goat_week>=1|
                                                  bush_meat_week>=1|
                                                  pork_week>=1|
                                                  camel_week>=1|
                                                  rabbit_week>=1|
                                                  intestine_week>=1|
                                                  fried_sausage_week>=1|
                                                  boiled_sausage_week>=1|
                                                  dry_cured_meat_week>=1|
                                                  salami_week>=1|
                                                  jagdwurst_bologna_week>=1|
                                                  insects_week>=1|
                                                  fatty_fish_week>=1|
                                                  lean_fish_week>=1|
                                                  fish_preparations_week>=1|
                                                  shell_fish_week>=1~1,
                                                  TRUE~0),
                          eggs=case_when(egg_week>=1~1,
                                         TRUE~0),
                          legumes_nuts_seeds=case_when(beans_broad_week>=1|
                                                       beans_canned_week>=1|
                                                       black_beans_week>=1|
                                                       chick_peas_week>=1|
                                                       cowpea_week>=1|
                                                       garden_peas_week>=1|
                                                       green_grams_week>=1|
                                                       soybean_week>=1|
                                                       nuts_almonds_week>=1|
                                                       seeds_week>=1|
                                                       banbara_week>=1|
                                                       coconut_week>=1|
                                                       jack_fruit_seed_week>=1|
                                                       pistachio_week>=1|
                                                       peanute_butter_week>=1|
                                                       peanut_week>=1|
                                                       total_ground_paste_veg_week>=1|
                                                       total_ground_paste_meat_week>=1~1,
                                                       TRUE~0),
                          milk_and_milk_products=case_when(milk_week>=1|
                                                           plain_yoghurt_buttermilk_week>=1|
                                                           sour_milk_week>=1|
                                                           flavoured_yoghurt_week>=1|
                                                           greek_yoghurt_week>=1|
                                                           cream_cheese_week>=1|
                                                           soft_cheese_week>=1|
                                                           semi_soft_firm_cheese_week>=1~1,
                                                           TRUE~0))
table(ado_dds)

ado_dds<-ado_dds%>%mutate(dds_score=starchy_staples+dark_green_leafy_vegetables+
                          vit_A_fruits_vegetables+other_fruits_vegetables+eggs+organ_meat+
                          meat_and_fish+legumes_nuts_seeds+milk_and_milk_products)


ado_dds_sum<-ado_dds[,c(1,153:161)]

ado_dds_sum<-ado_dds_sum%>%pivot_longer(cols=-participant_id,names_to ="variable",
                                        values_to="response")%>%
  group_by(variable,response)%>%
  summarise(count=n(),.groups = "drop")%>%
  mutate(response = ifelse(response==1,"Yes","No"))
ado_dds_sum<-ado_dds_sum%>%mutate(Percentage=(count/640)*100)

p_mdd_ado<-ado_dds_sum %>%
  filter(response == "Yes") %>%
  # calculate % of Yes across all variables
  ggplot(aes(x = reorder(variable, -Percentage), y = Percentage, fill = variable)) +
  geom_bar(stat = "identity", show.legend = FALSE,fill="darkgrey") +
  geom_text(aes(label = sprintf("%.1f%%", Percentage)), vjust = -0.5, size = 4) +  # % labels on bars
  labs(
    title = "Percentage of Adolescents Consuming Minimum Dietary Diversity Food Group",
    x = "Food Group",
    y = "Percentage (%)",
    caption = "Dietary diversity calculated using FAO recommendations"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_x_discrete(limits = c("starchy_staples",
                              "legumes_nuts_seeds",
                              "vit_A_fruits_vegetables",
                              "other_fruits_vegetables",
                              "milk_and_milk_products",
                              "eggs"
  ),
                   labels = c("starchy_staples"="Starchy staples",
                              "legumes_nuts_seeds"="Legumes, suts & seeds",
                              "other_fruits_vegetables"="Other fruits & vegeratbles",
                              "milk_and_milk_products"="Milk & silk products",
                              "vit_A_fruits_vegetables"="Other vitamin A rich fruits & vegetables",
                              "eggs"="Eggs"))+coord_flip()


p_mdd_ado
# Calculate mean and SE/SD for selected variables
summary_data <- nonpca %>%
  select(2,3,37:61) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    SE = sd(Value, na.rm = TRUE) / sqrt(n()),
    .groups = 'drop'
  )




colnames(nonpca_ch)=gsub("gd","day",colnames(nonpca_ch)) 
summary_data_ch<-nonpca_ch%>% 
  select(2:30) %>%
  pivot_longer(everything(),names_to = "variable",values_to = "value")%>%
  group_by(variable)%>%
  summarise(
    Mean=mean(value,na.rm=T),
    SD=sd(value,na.rm = T),
    SE=sd(value,na.rm = T)/sqrt(n()),
    .groups = 'drop'
  )




ggplot(summary_data, aes(x = Variable, y = Mean,fill = Variable)) +
  geom_bar(stat = "identity", color ="black", alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE), width = 0.2) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")+coord_flip()+
  labs(title = "Mean Consumption with Standard Error",x = "Food Items", y = "Consumption (g/day)")+
  scale_fill_manual(values = rainbow(nrow(summary_data)))



summary_datag50<-summary_data%>%subset(Mean>50)
p1<-ggplot(summary_datag50, aes(x = Variable, y = Mean)) +
  geom_bar(stat = "identity", position = position_dodge(0.9), 
           color = "black", alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE),
                position = position_dodge(0.9),
                width = 0.25,
                linewidth = 0.8)  +
  scale_x_discrete(labels = c(
    "white_bread_cereals_day" = "White Bread Cereals",
    "fermented_day" = "Fermented Dishes",
    "coffee_tea_day" = "Coffee & Tea",
    "soda_juices_day" = "Soda & Juices",
    "fruit_day"="Fruits",
    "vegetables_day"="Vegetables",
    "potatoes_group_day"="Potatoes",
    "roots_tubers_plantain_day"="Roots, Tubers & Plantains",
    "rice_pasta_day"="Rice & Pasta"
    
  ))+
  labs(title = "Mean Food Group Consumption by Group - Mothers",
       x = "Food Group",
       y = "Mean Consumption (g/day)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p1


summary_data50<-summary_data%>%subset(Mean<=50)
p2<-ggplot(summary_data50, aes(x = Variable, y = Mean)) +
  geom_bar(stat = "identity", position = position_dodge(0.9), 
           color = "black", alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE),
                position = position_dodge(0.9),
                width = 0.25,
                linewidth = 0.8)  +
  scale_x_discrete(labels = c(
    "whole_grain_bread_cereals_day" = "Whole Grain Bread & Cereals",
    "vegetarian_mixed_dishes_day" = "Vegetarian Mixed Dishes",
    "sweet_spreads_day" = "Sweet Spreads",
    "red_meat_day" = "Red Meat",
    "processed_meat_day" = "Processed Meat",
    "poultry_day" = "Poultry",
    "palm_oil_day" = "Palm Oil",
    "other_oils_day" = "Other Oils",
    "olive_oil_day" = "Olive Oil",
    "nuts_seeds_day" = "Nuts & Seeds",
    "meaty_mixed_dishes_day" = "Meaty Mixed Dishes",
    "margarine_day" = "Margarine",
    "fish_day" ="Fish",
    "egg_day" = "Eggs",
    "dairy_prodcuts_day" = "Dairy Products",
    "cookings_fat_day" = "Cooking Fats",
    "condiments_day" = "Condiments",
    "cakes_sweets_day" = "Cakes & Sweets",
    "nuts_seeds_day"="Nuts & Seeds"
  ))+
  labs(x = "Food Group",
       y = "Mean Consumption (g/day)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p2
p1/p2+plot_layout(heights = c(1,1))
library(cowplot)
plot_grid(p1, p2, ncol = 1, align = "v", axis = "lr")

summary_data<-summary_data%>%mutate(id="Adolescent")
summary_data_mo<-summary_data_mo%>%mutate(id="Mother")
summary_data_com<- bind_rows(summary_data,summary_data_mo)

# Plot
ggplot(summary_data, aes(x = Variable, y = Mean,fill = Variable)) +
  geom_bar(stat = "identity", color ="black", alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE), width = 0.2) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")+coord_flip()+
  labs(title = "Mean Consumption with Standard Error",x = "Food Items", y = "Consumption (g/day)")+
  scale_fill_manual(values = rainbow(nrow(summary_data)))

ggplot(summary_data_mo, aes(x = Variable, y = Mean)) +
  geom_bar(stat = "identity", position = position_dodge(0.9), 
           color = "black", alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE),
                position = position_dodge(0.9),
                width = 0.25,
                linewidth = 0.8) +
  scale_x_discrete(labels = c(
    "whole_grain_bread_cereals_day" = "Whole Grain Bread & Cereals",
    "white_bread_cereals_day" = "White Bread Cereals",
    "vegetarian_mixed_dishes_day" = "Vegetarian Mixed Dishes",
    "vegetables1_day" = "Vegetables",
    "sweet_spreads_day" = "Sweet Spreads",
    "soda_juices_day" = "Soda Juices",
    "roots_tubers_plantain_day" = "Roots, Tubers & Plantain",
    "rice_pasta_day" = "Rice & Pasta",
    "red_meat_day" = "Red Meat",
    "processed_meat_day" = "Processed Meat",
    "poultry1_day" = "Poultry",
    "palm_oil1_day" = "Palm Oil",
    "other_oils1_day" = "Other Oils",
    "olive_oil1_day" = "Olive Oil",
    "nuts_seeds_day" = "Nuts & Seeds",
    "meaty_mixed_dishes_day" = "Meaty Mixed Dishes",
    "margarine1_day" = "Margarine",
    "fruit_day" = "Fruits",
    "fish_day" ="Fish",
    "fermented_day" = "Fermented Dishes",
    "egg1_day" = "Eggs",
    "dairy_prodcuts_day" = "Dairy Products",
    "cooking_fats1_day" = "Cooking Fats",
    "condiments_day" = "Condiments",
    "coffee_tea_day" = "Coffee & Tea",
    "cakes_sweets_day" = "Cakes & Sweets",
    "legumes1_day"="Legumes",
    "potatoes1_day"="Potatoes",
    "vegetable_soups_stews_sauces_day"="Vegetables, Soups & Stews",
    "sodas_juices_day"="Sodas & Juices"
  ))+
  labs(title = "Mean Food Group Consumption by Group - Mothers'",
       x = "Food Group",
       y = "Mean Consumption (g/day)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+coord_flip()

#create a temp file to store values of indices created in order to combine them later into one data frame
temp1<-pca_wi[,c(1,158,159)]
temp2<-fvs[,c(1,165)]
temp3<-ado_dds[,c(1,162)] 
temp4<-left_join(temp1,temp2,by=c("participant_id"="participant_id"))
diversity_indices<-left_join(temp4,temp3,by=c("participant_id"="participant_id"))
d_cor<-cor(diversity_indices[,2:5], use = "pairwise.complete.obs")

d_cor_melt<-melt(d_cor)


ggplot(d_cor_melt, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", 
                       midpoint = 0, limits = c(-1, 1)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 6),
        axis.text.y = element_text(size = 6)) +
  labs(title = "Indices Correlations (|r| > 0.9)",
       x = "", y = "", fill = "Correlation")

cor.plot(d_cor,numbers = F,set.stars=T)
x_labels <- colnames(corrdata)
y_labels <- rownames(corrdata)

#Now we will generate tables for socioeconomic characteristics

socio$household_id<-sub("^0","",socio$household_id)
socio<-socio[,c(-7)]
ado_tab<-left_join(diversity_indices,socio,by=c("participant_id"="household_id"))
ado_tab$sex<-as.factor(ado_tab$sex)
ado_tab$school_level[ado_tab$school_level==""]<-"None"
ado_tab$school_level<-as.factor(ado_tab$school_level)
ado_tab$school_attendance<-as.factor(ado_tab$school_attendance)
ado_tab$sex<-factor(ado_tab$sex,levels =c(0,1), labels =c("Girl","Boy"))
ado_tab$school_attendance<-factor(ado_tab$school_attendance,levels =c(0,1), labels =c("No","Yes"))
str(ado_tab)
ado_tab<-
  ado_tab%>%
  mutate(school_level = case_when(school_level == "College" ~ "Higher education",
                                  school_level == "Junior secondary" ~ "Higher education",
                                  TRUE ~ school_level))

t2<-ado_tab%>%select(sex,adolescent_age,mother_age,school_level,simpson,entropy,
                     food_variety_score,dds_score)%>%
  tbl_summary(statistic = list(all_continuous()~"{mean} ({sd})",all_categorical()~"{n} ({p}%)"),
              type = list(adolescent_age~"continuous", dds_score~"continuous"),
              label = c(mother_age~"Mother's age",adolescent_age~"Age",school_level~"Education"))%>%
  as_gt()%>%gt::gtsave(filename = "tado2.docx")


ado_tab%>%select(new_ed,adolescent_age,simpson,entropy,food_variety_score,dds_score)%>%
  tbl_summary(statistic = list(all_continuous()~"{mean} ({sd})",all_categorical()~"{n} ({p}%)"),
              type = list(adolescent_age~"continuous", dds_score~"continuous"),
              label = c(adolescent_age~"Age",new_ed~"Education"))


table(ado_tab$school_level)
ado_tab<-ado_tab%>% mutate(new_ed = case_when(school_level== "Higher education" | school_level =="Secondary" ~ "Elementary education",
                                              TRUE ~"No education"))






df<-ado_tab%>%
  filter(!(is.na(sex)))%>%
  summarise(mean = mean(entropy),
            sd = sd(entropy))
  
table(ado_tab$school_level)
table(mo_tab$hhedu)
idx<-ado_tab$participant_id

diversity_indices<-
  diversity_indices%>%
  filter(participant_id %in% idx)


d_cor<-cor(diversity_indices[,2:5], use = "pairwise.complete.obs")
d_cor
corrplot(d_cor, order = 'hclust', addrect = 2)

#########Correlation plot among indices for adolescents###########

ggpairs(diversity_indices_combined,columns = 2:5,aes(color=id,alpha = 0.5),
        columnLabels = c("Simpson","Entropy","Food Variety Score", "Dietary Diversity Score"))

summary(diversity_indices$food_variety_score)

diversity_indices<-diversity_indices%>%mutate(id="Adolescent")
diversity_indices_mo<-diversity_indices_mo%>%mutate(id="Mother")
diversity_indices_ch<-diversity_indices_ch%>%mutate(id="Children")
diversity_indices_combined<-bind_rows(diversity_indices,diversity_indices_mo,diversity_indices_ch)

ggplot(diversity_indices_combined, aes(x = simpson, fill = id, color = id)) +
  geom_density(alpha = 0.4, linewidth = 1) +
  scale_fill_manual(values = c("Adolescent" = "blue", "Mother" = "red", "Children" ="green")) +
  scale_color_manual(values = c("Adolescent" = "darkblue", "Mother" = "darkred", "Children"="darkgreen")) +
  labs(title = "Density Comparison",
       x = "Simpson",
       y = "Density") 
  theme_minimal()

simpson_combined<-ggplot(diversity_indices_combined, aes(x = simpson, y = id, fill = id)) +
  geom_density_ridges(alpha = 0.6, scale = 1.5) +
  scale_fill_manual(values = c("Adolescent" = "blue", "Mother" = "red", "Children" ="green")) +
  labs(title = "Distribution Comparison - Simpson Index",
       x = "Simpson Diversity Index",
       y = "Group") +
  theme_minimal() +
  theme(legend.position = "none")+scale_y_discrete(limits = c("Mother",
                                                              "Adolescent",
                                                              "Children"))

simpson_combined

entropy_combined<-ggplot(diversity_indices_combined, aes(x = entropy, y = id, fill = id)) +
  geom_density_ridges(alpha = 0.6, scale = 1.5) +
  scale_fill_manual(values = c("Adolescent" = "blue", "Mother" = "red", "Children" ="green")) +
  labs(title = "Distribution Comparison - Entropy Index",
       x = "Entropy Diversity Index",
       y = "Group") +
  theme_minimal() +
  theme(legend.position = "none")+scale_y_discrete(limits = c("Mother",
                                                              "Adolescent",
                                                              "Children"))

ggplot(diversity_indices_combined, aes(x = id, y = dds_score, color = id)) +
  geom_violin(alpha = 0.6, trim = FALSE) +
  geom_jitter(width = 0.2, alpha = 0.3, size = 1.5) +
  geom_boxplot(width = 0.1, alpha = 0.8, outlier.shape = NA) +
  scale_fill_manual(values = c("Adolescent" = "#3498DB", "Mother" = "#E74C3C")) +
  scale_y_continuous(breaks = 0:9) +
  labs(title = "Distribution Comparison",
       x = "Group",
       y = "Score (0-9)") +
  theme_minimal() +
  theme(legend.position = "none")


ggplot(diversity_indices_combined, aes(x = food_variety_score, color = id, fill = id)) +
  geom_density(alpha = 0.2, linewidth = 1.2) +
  scale_color_manual(values = c("Adolescent" = "blue", "Mother" = "red", "Children" ="green")) +
  scale_fill_manual(values = c("Adolescent" = "blue", "Mother" = "red", "Children" ="green")) +
  labs(title = "Density Plot - Food Variety Score",
       x = "Food Variety Score",
       y = "Density",
       color = "Group",
       fill = "Group") +
  theme_minimal()

##We will calculate Jaccard dissimilarity in the next section for measure diversity of food groups
nutrient_matrix<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/nutrient_data.csv")
food_group_jac<-nonpca[,c(1:3,37:61)]
food_group_jac<-food_group_jac%>%replace(is.na(.),0)
df_nut<-nutrient_matrix[,c(1,2,7,8,13)]
write.csv2(df_nut,"C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Manuscript/attribute_matrix.csv")
df_nut<-
  df_nut%>%
  mutate(df_nut[,c(3:5)]/1000)  ###these nutrients are in milligrams (10^-3)

correct_order <- df_nut$food_group_day

food_group_jac<-
  food_group_jac%>%
  select(participant_id,all_of(correct_order))

food_mat<-
  food_group_jac%>%
  select(-participant_id)%>%as.matrix

nu_mat<-
  df_nut%>%
  select(-food_group_day)%>%as.matrix()

total_grams_per_food <- colSums(food_mat)


total_nutrient_matrix <- diag(total_grams_per_food) %*% nu_mat

food_group_labels <- c(
  "whole_grain_bread_cereals_day" = "Whole Grain Bread & Cereals",
  "white_bread_cereals_day" = "White Bread Cereals",
  "vegetarian_mixed_dishes_day" = "Vegetarian Mixed Dishes",
  "vegetables_day" = "Vegetables",
  "sweet_spreads_day" = "Sweet Spreads",
  "soda_juices_day" = "Soda Juices",
  "roots_tubers_plantain_day" = "Roots, Tubers & Plantain",
  "potatoes_group_day" = "Potatoes",
  "rice_pasta_day" = "Rice & Pasta",
  "red_meat_day" = "Red Meat",
  "processed_meat_day" = "Processed Meat",
  "poultry_day" = "Poultry",
  "palm_oil_day" = "Palm Oil",
  "other_oils_day" = "Other Oils",
  "olive_oil_day" = "Olive Oil",
  "nuts_seeds_day" = "Nuts & Seeds",
  "meaty_mixed_dishes_day" = "Meaty Mixed Dishes",
  "margarine_day" = "Margarine",
  "fruit_day" = "Fruits",
  "fish_day" ="Fish",
  "fermented_day" = "Fermented Dishes",
  "egg_day" = "Eggs",
  "dairy_prodcuts_day" = "Dairy Products",
  "cookings_fat_day" = "Cooking Fats",
  "condiments_day" = "Condiments",
  "coffee_tea_day" = "Coffee & Tea",
  "cakes_sweets_day" = "Cakes & Sweets"
)

rownames(total_nutrient_matrix) <- df_nut$food_group_day
rownames(total_nutrient_matrix) <- food_group_labels[rownames(total_nutrient_matrix)]

jvalue_ado<-as.vector(food_dist)
mean(jvalue_ch)
sd(jvalue_ch)

food_dist <- vegdist(total_nutrient_matrix, method = "jaccard")
food_dist_matrix <- as.matrix(food_dist)


range(diversity_indices_ch$dds_score)
jaccard_distance_ado<-
  write.csv2(food_dist_matrix,"C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Manuscript/jaccard_matrix_ado.csv")


pheatmap(food_dist_matrix,
         clustering_method = "average",
         color = colorRampPalette(c("white", "#2c7bb6"))(100),
         main = "Jaccard Distance Between Foods")

pheatmap(
  food_dist_matrix,
  clustering_method = "average",
  main = "Jaccard Dissimilarity Between Food Items",
  color = colorRampPalette(c("navy", "white", "firebrick3"))(200),
  border_color = NA,
  angle_col = 45,
  height = 20,
  width = 10
)

range(children$age_months)


library(dendextend)

hc<-hclust(food_dist,method = "average")
dend <- as.dendrogram(hc)

dend %>%
  set("branches_k_color", k = 4) %>%    # change k to your number of clusters
  set("labels_cex", 0.6) %>%            # label size, reduce if many items
  set("branches_lwd", 1.5) %>%          # branch line width
  plot(main = "Food Groups by Jaccard Distance - Adolescents",
       horiz = T) 

jaccard_plot_ado


plot(
  dend,
  main = "Circular Dendrogram of Food Groups",
  type = "rectangle"
)

ggplot(jaccard_long, aes(x = participant1, y = participant2, fill = jaccard_dissimilarity)) +
  geom_tile() +
  scale_fill_viridis_c(option = "plasma", direction = -1) +
  labs(
    title = "Jaccard Dissimilarity Between Participants",
    x = "Participant",
    y = "Participant",
    fill = "Jaccard Dissimilarity"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  )


median(diversity_indices$food_variety_score)
median(diversity_indices_mo$food_variety_score)
iqf_fvs<-diversity_indices_combined%>%group_by(id)%>%summarise(q1=quantile(food_variety_score,0.25,na.rm=T),
                                                               q3=quantile(food_variety_score,0.75,na.rm=T), 
                                                               m=median(food_variety_score))
iqf_fvs<-diversity_indices_combined%>%group_by(id)%>%summarise(sd=sd(food_variety_score), 
                                                               m=mean(food_variety_score))

iqf_dds<-diversity_indices_combined%>%group_by(id)%>%summarise(q1=quantile(dds_score,0.25,na.rm=T),
                                                               q3=quantile(dds_score,0.75,na.rm=T), 
                                                               m=median(dds_score))
iqf_dds<-diversity_indices_combined%>%group_by(id)%>%summarise(sd=sd(dds_score), 
                                                               m=mean(dds_score))

iqf_simp<-diversity_indices_combined%>%group_by(id)%>%summarise(q1=quantile(simpson,0.25,na.rm=T),
                                                               q3=quantile(simpson,0.75,na.rm=T), 
                                                               m=median(simpson))
iqf_simp<-diversity_indices_combined%>%group_by(id)%>%summarise(sd=sd(simpson), 
                                                               m=mean(simpson))

iqf_entr<-diversity_indices_combined%>%group_by(id)%>%summarise(q1=quantile(entropy,0.25,na.rm=T),
                                                                q3=quantile(entropy,0.75,na.rm=T), 
                                                                m=median(entropy))
iqf_entr<-diversity_indices_combined%>%group_by(id)%>%summarise(sd=sd(entropy), 
                                                                m=mean(entropy))


write.csv2(iqf_fvs,"C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/fvs.csv")
write.csv2(iqf_entr,"C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/ent.csv")
write.csv2(iqf_simp,"C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/simp.csv")





p <- c(0.4, 0.3, 0.2, 0.1)
hill <- function(p, q) {
  if (q == 1) {
    return(exp(-sum(p * log(p))))
  } else {
    return((sum(p^q))^(1 / (1 - q)))
  }
}
q_values <- seq(0, 5, by = 0.1)

Nq <- sapply(q_values, function(q) hill(p, q))

df_plot <- data.frame(q = q_values, Nq = Nq)

ggplot(df_plot, aes(x = q, y = Nq)) +
  geom_line() +
  labs(x = "Order of diversity (q)",
       y = "Hill number (Nq)",
       title = "Diversity Profile") +
  theme_minimal()

library(ggplot2)
library(ggfortify)

# Run PCA on your matrix
pca_result <- prcomp(total_nutrient_matrix, scale. = TRUE)

install.packages("ggpointdensity")
library(ggfortify)
library(ggpointdensity)
library(GGally)
library(viridis)
# Quick biplot
autoplot(pca_result, 
         loadings = TRUE,
         loadings.label = TRUE,
         loadings.label.size = 4,
         loadings.colour = "red",
         loadings.label.colour = "red") +
  theme_minimal() +
  labs(title = "Biplot of Food Groups by Attributes")

biplot(pca_result, 
       cex = c(0.7, 0.9),        # text size for points and arrows
       col = c("black", "red"))   # points and arrows colors


cor<-diversity_indices_combined %>%
  group_by(id) %>%
  summarise(rho = cor(entropy, dds_score, method = "spearman", use = "complete.obs"))
# Define colors for your 3 age groups
age_colors <- c("Children" = "#2d004b",   # replace with your actual age group names
                "Adolescent" = "#1a7837", 
                "Mother" = "#d95f02")
# Custom lower panel - heatscatter colored by density
lower_fn <- function(data, mapping) {
  mapping$colour <- NULL
  
  x_var <- as.character(mapping$x)[2]
  y_var <- as.character(mapping$y)[2]
  
  # Check if either variable is DDI (discrete)
  if (x_var == "ddi" | y_var == "ddi") {
    ggplot(data, mapping) +
      geom_jitter(aes(color = after_stat(density)),
                  size = 0.4, alpha = 0.5,
                  width = 0.15, height = 0) +
      scale_color_viridis(option = "magma", direction = -1) +
      theme_minimal() +
      theme(legend.position = "none")
  } else {
    ggplot(data, mapping) +
      stat_pointdensity(size = 0.5, adjust = 0.8) +
      scale_color_viridis(option = "magma", direction = -1,
                          name = "Number of\npeople") +
      theme_minimal() +
      theme(legend.position = "none")
  }
}

# Custom diagonal panel - density by age group
diag_fn <- function(data, mapping) {
  ggplot(data, mapping) +
    geom_density(aes(color = id), linewidth = 0.9, adjust = 1.2) +
    scale_color_manual(values = age_colors) +
    theme_minimal() +
    theme(legend.position = "none",
          panel.grid.minor = element_blank())
}

# Custom upper panel - Spearman rho + legend
upper_fn <- function(data, mapping) {
  x <- eval_data_col(data, mapping$x)
  y <- eval_data_col(data, mapping$y)
  group <- data$id
  
  # Calculate rho per age group
  rhos <- tapply(seq_along(x), group, function(i) {
    round(cor(x[i], y[i], method = "spearman", use = "complete.obs"), 2)
  })
  
  # Force specific order
  ordered_groups <- c("Children", "Adolescent", "Mother")
  
  rho_df <- data.frame(
    label = paste0(ordered_groups, "  \u03c1 = ", rhos[ordered_groups]),
    color = age_colors[ordered_groups],
    y_pos = c(0.65, 0.50, 0.35)   # tighter spacing, centered in box
  )
  
  ggplot() +
    annotate("text", x = 0.5, y = rho_df$y_pos[1],
             label = rho_df$label[1], color = rho_df$color[1],
             size = 3, fontface = "italic", hjust = 0.5) +
    annotate("text", x = 0.5, y = rho_df$y_pos[2],
             label = rho_df$label[2], color = rho_df$color[2],
             size = 3, fontface = "italic", hjust = 0.5) +
    annotate("text", x = 0.5, y = rho_df$y_pos[3],
             label = rho_df$label[3], color = rho_df$color[3],
             size = 3, fontface = "italic", hjust = 0.5) +
    xlim(0, 1) + ylim(0, 1) +        # fix the coordinate space
    theme_void()
}
# Build pairs plot
ggpairs(
  diversity_indices_combined %>% select(simpson, entropy, dds_score, id),  # replace with your column names
  columns = 1:3,
  aes(color = id),
  lower = list(continuous = lower_fn),
  diag  = list(continuous = diag_fn),
  upper = list(continuous = upper_fn),
  columnLabels = c("Simpson",    # or just c("Hill0", "Hill1", "Hill2")
                   "Entropy", 
                   "Dietary Diversity Score")
) +
  theme_minimal() +
  theme(strip.text = element_text(size = 10))


??eRm::RM()
