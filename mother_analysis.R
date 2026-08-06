
###########################################################
###########################################################
#######################Mother Analysis#####################
###########################################################
###########################################################
###r

mo<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/grams_per_day_20251031_1002_mother_Kenya.csv")
mo_week<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/freq_per_week_20251108_1450_mother_kenya.csv")
socio_mo<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/socio_demographic_mother.csv", dec = ".")
mo<-mo%>%mutate(potatoes_group_day= potatoes_day+pan_fried_potatoes_day+sweet_potatoes_day+sweet_potatoes_bio_day)
socio_mo$hhage<-socio_mo$hhage/1000
socio_mo$hhsex<-as.factor(socio_mo$hhsex)
socio_mo$hhreligion<-as.factor(socio_mo$hhreligion)
socio_mo$hh_martial<-as.factor(socio_mo$hh_martial)
socio_mo$hhedu<-as.factor(socio_mo$hhedu)
socio_mo$hh_pri_occupation<-as.factor(socio_mo$hh_pri_occupation)
socio_mo$household_id<-sub("^0","",socio_mo$household_id)
mo_tab<-left_join(diversity_indices_mo,socio_mo,by=c("participant_id"="household_id"))
mo_tab <- mo_tab %>%
  mutate(hh_pri_occupation = case_when(hh_pri_occupation == "" ~ "Unemployed",
                                       hh_pri_occupation == "None"~ "Unemployed",
                                       TRUE ~ hh_pri_occupation
  ))

mo_tab<-mo_tab[complete.cases(mo_tab),]
idxm<-mo_tab$participant_id

diversity_indices_mo<-mo_tab[,c(-6:-11)]



momis<-mo_tab%>%select(participant_id,simpson,entropy,hh_martial,hh_pri_occupation,hhreligion,hhsex,hhedu,hhage,dds_score,food_variety_score)%>%
  summarise(across(everything(), ~sum(is.na(.))))


sum(duplicated(mo_tab$participant_id))

length(unique(na.omit(mo_tab)$participant_id))

mo_tab2<-
  mo_tab%>%
  distinct(participant_id, .keep_all = T)

#table
t2m<-mo_tab2%>%select(hhage,hhedu,hh_pri_occupation,hhsex,simpson,entropy,
                    food_variety_score,dds_score)%>%
  tbl_summary(statistic = list(all_continuous() ~"{mean} ({sd})",
                               all_categorical() ~ "{n} ({p}%)"),
              type = list(hhage~"continuous", dds_score ~ "continuous"),
              label = c(hhage~"Age",hhedu ~"Education",
                        hh_pri_occupation~"Primary Occupation"))%>% 
  as_gt()%>%gt::gtsave(filename = "tmo2.docx")


t2m<-mo_tab2%>%select(hhage,hhedu,hh_pri_occupation,hhsex,simpson,entropy,
                      food_variety_score,dds_score)%>%
  tbl_summary(statistic = list(all_continuous() ~"{mean} ({sd})",
                               all_categorical() ~ "{n} ({p}%)"),
              type = list(hhage~"continuous", dds_score ~ "continuous"),
              label = c(hhage~"Age",hhedu ~"Education",
                        hh_pri_occupation~"Primary Occupation"))

table(mo_tab2$hh_pri_occupation, useNA = "always")
mo_tab2<-mo_tab2[,c(-12)]
mo_tab2<-mo_tab2%>% mutate(new_ed = case_when(hhedu== "Higher education" | hhedu =="Secondary" ~ "Elementary education",
                                              TRUE ~"No education"))

mo_tab2<-mo_tab2%>% mutate(new_occ = case_when(hh_pri_occupation=="House chores" ~ "House chores", 
                                               hh_pri_occupation=="Salaried employment" | hh_pri_occupation=="School" ~ " Skilled worker",
                                               hh_pri_occupation=="Self employment" ~ "Business",
                                               TRUE ~ hh_pri_occupation))

mo_tab2%>%
  select(new_ed,new_occ,simpson,entropy,food_variety_score,dds_score,hhage)%>%
  tbl_summary(statistic = list(all_continuous() ~"{mean} ({sd})",
                               all_categorical() ~ "{n} ({p}%)"),
              type = list(hhage~"continuous", dds_score ~ "continuous"),
              label = c(hhage~"Age",new_ed ~"Education",
                        new_occ~"Primary Occupation"))

table(mo_tab2$new_ed)
table(mo_tab$hh_pri_occupation)



######Mean food group consumption plot#########

summary_datag50<-summary_data_mo%>%subset(Mean>50)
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
    "fruit_day"="Fruits",
    "vegetables_day"="Vegetables",
    "rice_pasta_day"="Rice & pasta",
    "roots_tubers_plantain_day"="Roots, Tubers & Plantains",
    "potatoes_group_day"="Potatoes"
  ))+
  labs(title = "Mean Food Group Consumption by Group - Mothers",
       x = "Food Group",
       y = "Mean Consumption (g/day)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p1


summary_data50<-summary_data_mo%>%subset(Mean<=50)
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
    "soda_juices_day"="Soda Juices"
  ))+
  labs(x = "Food Group",
       y = "Mean Consumption (g/day)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p2
p1/p2+plot_layout(heights = c(1,1))
library(cowplot)
plot_grid(p1, p2, ncol = 1, align = "v", axis = "lr")



summary_data_mo <- nonpca_mo %>%
  select(2,3,35:59) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    SE = sd(Value, na.rm = TRUE) / sqrt(n()),
    .groups = 'drop'
  )


mean(ado_tab$food_variety_score)
sd(ado_tab$food_variety_score)
mean(mo_tab$food_variety_score, na.rm = T)
sd(mo_tab$food_variety_score, na.rm = T)
summary(ado_tab$food_variety_score)
summary(mo_tab$food_variety_score, na.rm=T)
#store variables not used for pca in a separate data frame
nonpca_mo<-mo[,c(1,111,113,168:223)]
nonpca_mo<-nonpca_mo%>%replace(is.na(.),0)

#store variables used ofr PCA in one data frame
pca_mo<-mo[,c(1,5:165)]

#check which variables might not be eligible for PCA due to zero or NA variance 
pca_mo<-pca_mo%>%replace(is.na(.),0) #first replace NA with zero in all the columns
which(apply(pca_mo[,c(-1)], 2, var)==0) 

#remove columns with zero 0r NA variance
pca_mo<-pca_mo[,c(-12,-13,-28,-29,-95,-118)]
KMO(pca_mo[,-1])

#First create a correlation matrix to perform kaiser-meyer-oolkin test and bartlett test of sphericity
cor_matrix_mo<-cor(pca_mo[,c(-1)],use = "pairwise.complete.obs")


#Eligibility test for PCA 
KMO(pca[,c(-1)]) #This test is not working because the matrix has determinant zero 
cortest.bartlett(cor_matrix_clean,n=nrow(pca))

median(diversity_indices_mo$entropy)

##We need to filter out highly correlated food items to deal with this problem
high_cor <- findCorrelation(cor_matrix_mo, cutoff = 0.90)#store values of highly correlated variables in a vector
if (length(high_cor) > 0) {
  pca_reduced_mo <- pca_mo[, -1][, -high_cor] #remove those variables to create a sub data frame
} else {
  pca_reduced_mo <- pca_mo[, -1]
}

#create a new correlation matrix after removing the highly correlated variables
cor_matrix_clean_mo<-cor(pca_reduced_mo, use = "pairwise.complete.obs")

#create a visualization to see highly correlated variables (this is optional, just for personal information)
cor_melt <- melt(cor_matrix_mo)# Melt for ggplot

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
KMO(pca_reduced_mo) #test of sampling adequacy
cortest.bartlett(cor_matrix_clean_mo, n= nrow(pca_reduced_mo)) #check if identity matrix and correlation matrix are different

#calculation of diversity indices 
pca_mo<-pca_mo%>%mutate(total_grams_per_day = rowSums(pca_mo[,-1], na.rm = T))
pca_mo_wi<-pca_mo

pca_mo_wi[,2:156]<-pca_mo[,2:156]/pca_mo$total_grams_per_day

pca_mo_wi<-pca_mo_wi%>% mutate(simpson= 1 - rowSums(pca_mo_wi[,2:156]^2, na.rm = T))
pca_mo_wi<-pca_mo_wi%>% mutate(entropy= rowSums(pca_mo_wi[,2:156]*log(1/pca_mo_wi[,2:156]), na.rm = T))

#calculate food variety scode
fvs_mo<-mo[,c(1,5:165)]

fvs_mo[, 2:156] <- ifelse(fvs_mo[, 2:156] > 0, 1, 0)
fvs_mo<-fvs_mo%>%mutate(food_variety_score= rowSums(fvs_mo[,2:156], na.rm = T))

#calcualte dietary diversity score
#We will first create food groups a per FAO guidelines to calculate dietary diversity score 
#based on weekly frequency data

mo_dds<-mo_week[,c(1,5,6,7:151,161,177,167,183)]

mo_dds[,c(2:152)]<-mo_dds[,c(2:152)]/7
mo_dds<-mo_dds%>%mutate(starchy_staples = case_when(rye_multigrain_bread_week>=1|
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


mo_dds<-mo_dds%>%mutate(dds_score=starchy_staples+dark_green_leafy_vegetables+
                          vit_A_fruits_vegetables+other_fruits_vegetables+eggs+organ_meat+
                          meat_and_fish+legumes_nuts_seeds+milk_and_milk_products)




mo_dds_sum<-mo_dds[,c(1,153:161)]
mo_dds_sum<-mo_dds_sum%>%pivot_longer(cols=-participant_id,names_to ="variable",
                                      values_to="response")%>%
  group_by(variable,response)%>%
  summarise(count=n(),.groups = "drop")%>%
  mutate(response = ifelse(response==1,"Yes","No"))
mo_dds_sum<-mo_dds_sum%>%mutate(Percentage=(count/626)*100)


####MDD plot Mohter####

custom_order <- c(
  "starchy_staples",
  "legumes_nuts_seeds",
  "vit_A_fruits_vegetables",
  "other_fruits_vegetables",
  "milk_and_milk_products",
  "eggs"
)


p_mdd_mo<-mo_dds_sum%>%
  filter(response == "Yes") %>%
  # calculate % of Yes across all variables
  ggplot(aes(x = variable, y = Percentage, fill = variable)) +
  geom_bar(stat = "identity", show.legend = FALSE,fill="darkgrey") +
  geom_text(aes(label = sprintf("%.1f%%", Percentage)), vjust = -0.5, size = 4) +  # % labels on bars
  labs(
    title = "Percentage of Mother's Consuming Minimum Dietary Diversity Food Group",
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
                              "eggs") ,
                   labels = c("starchy_staples"="Starchy staples",
                              "legumes_nuts_seeds"="Legumes, suts & seeds",
                              "other_fruits_vegetables"="Other fruits & vegeratbles",
                              "milk_and_milk_products"="Milk & silk products",
                              "vit_A_fruits_vegetables"="Other vitamin A rich fruits & vegetables",
                              "eggs"="Eggs"))+
  coord_flip()

p_mdd_mo
# Calculate mean and SE/SD for selected variables
summary_data_mo <- dds_mo %>%
  select(2:27) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    SE = sd(Value, na.rm = TRUE) / sqrt(n()),
    .groups = 'drop'
  )

#plot
ggplot(summary_data_mo, aes(x = Variable, y = Mean,fill = Variable)) +
  geom_bar(stat = "identity", color ="black", alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE), width = 0.2) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")+coord_flip()+
  labs(title = "Mean Consumption with Standard Error",x = "Food Items", y = "Consumption (g/day)")+
  scale_fill_manual(values = rainbow(nrow(summary_data_mo)))

#create a temp file to store values of indices creaed in order to combine them later into one data frame
temp1<-pca_mo_wi[,c(1,158,159)]
temp2<-fvs_mo[,c(1,163)]
temp3<-mo_dds[,c(1,162)] 
temp4<-left_join(temp1,temp2,by=c("participant_id"="participant_id"))
diversity_indices_mo<-left_join(temp4,temp3,by=c("participant_id"="participant_id"))
d_cor<-cor(diversity_indices[,2:5], use = "pairwise.complete.obs")




##We will calculate Jaccard dissimilarity in the next section for measure diversity of food groups

food_group_jac_mo<-nonpca_mo[,c(1:3,35:59)]
df_nut<-nutrient_matrix[,c(1,2,7,8,13)]
df_nut<-df_nut%>%mutate(df_nut[,c(3:5)]/1000) ###these nutrients are in milligrams (10^-3) ###these nutrients are in milligrams (10^-3)
correct_order <- df_nut$food_group_day
food_group_jac_mo<-food_group_jac_mo%>%select(participant_id,all_of(correct_order))
food_mat_mo<-food_group_jac_mo%>%select(-participant_id)%>%as.matrix
nu_mat<-df_nut%>%select(-food_group_day)%>%as.matrix()
total_grams_per_food_mo <- colSums(food_mat_mo)
total_nutrient_matrix_mo <- diag(total_grams_per_food_mo) %*% nu_mat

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
rownames(total_nutrient_matrix_mo) <- df_nut$food_group_day
rownames(total_nutrient_matrix_mo) <- food_group_labels[rownames(total_nutrient_matrix_mo)]
jvalue_mo<-as.vector(food_dist_mo)
mean(jvalue_mo)
sd(jvalue_mo)
food_dist_mo <- vegdist(total_nutrient_matrix_mo, method = "jaccard")
food_dist_matrix_mo <- as.matrix(food_dist_mo)

jaccard_distance_ado<-
  write.csv2(food_dist_matrix_mo,"C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Manuscript/jaccard_matrix_mo.csv")

pheatmap(
  food_dist_matrix_mo,
  clustering_method = "average",
  main = "Jaccard Dissimilarity Between Food Items",
  color = colorRampPalette(c("navy", "white", "firebrick3"))(200),
  border_color = NA,
  angle_col = 45,
  height = 20,
  width = 10,
)

hc<-hclust(food_dist_mo,method = "average")
dend_mo <- as.dendrogram(hc)

dend_mo %>%
  set("branches_k_color", k = 4) %>%    # change k to your number of clusters
  set("labels_cex", 0.6) %>%            # label size, reduce if many items
  set("branches_lwd", 1.5) %>%          # branch line width
  plot(main = "Food Groups by Jaccard Distance - Mothers",
       horiz = T) 


plot(
  dend,
  main = "Circular Dendrogram of Food Groups",
  type = "rectangle"
)
