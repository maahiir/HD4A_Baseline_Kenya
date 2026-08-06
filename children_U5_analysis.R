###########################################################
###########################################################
##################Children U5 Analysis#####################
###########################################################
###########################################################
##fjh
library(haven)



table(children$edulevel_m2b)
children<-read_sas("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/baseline_mahir.sas7bdat")
raw<-read_dta("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/membre_Baseline.dta")
raw<-raw%>%filter(age<=5)

table(children$spjob12b, useNA = "always")
table(children$edulevel_m2b, useNA = "always")


socio_ch<-children[,c(1,247:250)]
ch_tab<-left_join(socio_ch,diversity_indices_ch,by=c("participant_id"="participant_id"))

ch_tab%>%select(age_mother,edulevel_m2b,spjob12b,food_variety_score,simpson,entropy,dds_score)%>%
  tbl_summary(statistic = list(all_continuous() ~"{mean} ({sd})",
                               all_categorical() ~ "{n} ({p}%)"),
              type = list(age_mother~"continuous", dds_score ~ "continuous"),
              label = c(age_mother~"Age",edulevel_m2b ~"Education",
                        spjob12b~"Primary Occupation"))



diet_cu5<-diet_cu5%>% distinct(id_membre, .keep_all = T)
diet_cu5<-raw[,c(9,111:261)]
diet_cu5<-diet_cu5[,c(254:404)]
diet_cu5<-inner_join(children,diet_cu5,by=c("participant_id"="id_membre"))
mdd_ch<-children[,c(1,5:243, 253)]

mdd_ch<-mdd_ch%>%
  mutate(grains_roots_tubers_plantains = case_when(white_bread_cereals_gd>0|
                                                   roots_tubers_gd>0|
                                                   whole_grain_bread_cereals_gd>0|
                                                   potatoes1_gd>0~1,
                                                   TRUE~0),
         pulses_nuts_seeds = case_when(nuts_seeds_gd>0|
                                       legumes1_gd>0~1,
                                       TRUE~0),
         dairy_products = case_when(dairy_products_gd>0~1,
                                    TRUE~0),
         flesh_foods = case_when(fish_gd>0|
                                 meaty_mixed_dishes_gd>0|
                                 processed_meat_gd>0|
                                 poultry1_gd>0|
                                 red_meat_gd>0~1,
                                 TRUE~0),
         eggs=case_when(egg1_gd>0~1,
                        TRUE~0),
         vit_A_fruits_vegetables=case_when(Total_palmnut_oil_veg>0|
                                           Total_palmnut_oil_meat>0|
                                           carrots_day>0|
                                           cooked_white_cabbage_day>0~1,
                                           TRUE~0),
         other_fruits_vegetables=case_when(tomatoes_day>0|
                                           lettuce_endive_day>0|
                                           cucumber_day>0|
                                           peppers_day>0|
                                           leaves_spinach_day>0|
                                           egg_plant_day>0|
                                           beans_day>0|
                                           garlic_raw_day>0|
                                           garlic_cooked_day>0|
                                           onions_raw_day>0|
                                           onions_cooked_day>0~1,
                                           TRUE~0))
mdd_ch<-mdd_ch[,c(1,241:248)]
mdd_ch<-mdd_ch|>mutate(dds_score=breastmilk_status+grains_roots_tubers_plantains+pulses_nuts_seeds+dairy_products+eggs+
                         flesh_foods+vit_A_fruits_vegetables+other_fruits_vegetables)
ch_dds<-mdd_ch[,c(1,10)]
mdd_ch_sum<-mdd_ch[,c(1:9)]
mdd_ch_sum<-mdd_ch_sum%>%
  pivot_longer(cols = -participant_id,names_to = "variable",values_to = "response")%>%
  group_by(variable,response)%>%
  summarise(count=n(),.groups = "drop")%>%mutate(response=ifelse(response==1,"Yes","No"))

mdd_ch_sum<-mdd_ch_sum%>%mutate(Percentage = (count/626)*100)




######Mean food group consumption plot#########

summary_datag50<-summary_data_ch%>%subset(Mean>50)
p1<-ggplot(summary_datag50, aes(x = variable, y = Mean)) +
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
    "dairy_products_day"="Dairy products"
  ))+
  labs(title = "Mean Food Group Consumption by Group - Children",
       x = "Food Group",
       y = "Mean Consumption (g/day)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p1


summary_data50<-summary_data_ch%>%subset(Mean<=50)
p2<-ggplot(summary_data50, aes(x = variable, y = Mean)) +
  geom_bar(stat = "identity", position = position_dodge(0.9), 
           color = "black", alpha = 0.7) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE),
                position = position_dodge(0.9),
                width = 0.25,
                linewidth = 0.8)  +
  scale_x_discrete(labels = c(
    "whole_grain_bread_cereals_day" = "Whole Grain Bread & Cereals",
    "vegetarian_mixed_dishes_day" = "Vegetarian Mixed Dishes",
    "vegetables1_day"="Vegetables",
    "sweet_spreads_day" = "Sweet Spreads",
    "red_meat_day" = "Red Meat",
    "roots_tubers_day"="Roots, Tubers & Plantain",
    "processed_meat_day" = "Processed Meat",
    "poultry_day" = "Poultry",
    "palm_oil1_day" = "Palm Oil",
    "other_oils1_day" = "Other Oils",
    "olive_oil1_day" = "Olive Oil",
    "nuts_seeds_day" = "Nuts & Seeds",
    "meaty_mixed_dishes_day" = "Meaty Mixed Dishes",
    "margarine1_day" = "Margarine",
    "fish_day" ="Fish",
    "egg1_day" = "Eggs",
    "dairy_prodcuts_day" = "Dairy Products",
    "cooking_fats1_day" = "Cooking Fats",
    "condiments_day" = "Condiments",
    "cakes_sweets_day" = "Cakes & Sweets",
    "soda_juices_day"="Soda Juices",
    "legumes1_day"="Legumes",
    "vegetable_soups_stews_sauces_day"="Vegetables Soups & Stews",
    "potatoes1_day"="Potatoes"
  ))+
  labs(x = "Food Group",
       y = "Mean Consumption (g/day)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
p2

library(cowplot)
plot_grid(p1, p2, ncol = 1, align = "v", axis = "lr")


####MMD plot for children#####
custom_order_ch <- c(
  "breastmilk_status",
  "pulses_nuts_seeds",
  "grains_roots_tubers_plantains",
  "vit_A_fruits_vegetables",
  "other_fruits_vegetables",
  "dairy_products",
  "eggs",
  "flesh_foods"
)

mdd_ch_sum <- mdd_ch_sum %>%
  mutate(newvariable = factor(variable, levels = custom_order_ch))

p_ch_mdd
p_ch_mdd<-mdd_ch_sum %>%
  filter(response == "Yes") %>%
 # calculate % of Yes across all variables

  ggplot(aes(x = variable, y = Percentage, fill = variable)) +
  geom_bar(stat = "identity", show.legend = FALSE, fill="darkgrey") +
  geom_text(aes(label = sprintf("%.1f%%", Percentage)), vjust = -0.5, size = 4) +  # % labels on bars
  labs(
    title = "Percentage of Children Consuming Minimum Dietary Diversity Food Group",
    x = "Food Group",
    y = "Percentage (%)",
    caption = "Divetary diverstiy calculated using IYCF recommendation by UNICEF & WHO"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_x_discrete(limits = c("breastmilk_status",
                              "pulses_nuts_seeds",
                              "grains_roots_tubers_plantains",
                              "vit_A_fruits_vegetables",
                              "other_fruits_vegetables",
                              "dairy_products",
                              "eggs",
                              "flesh_foods"),
                   labels=c("grains_roots_tubers_plantains"="Roots & Tubers",
                            "flesh_foods"="Meat & Organs",
                            "other_fruits_vegetables" ="Fruits & Vegetables",
                            "pulses_nuts_seeds"="Legumes, Nuts & Seeds",
                            "breastmilk_status"="Breastmilk",
                            "dairy_products"="Dairy",
                            "vit_A_fruits_vegetables"="Vitamin A Rich Fruits & Vegetables",
                            "eggs"="Eggs"))+coord_flip()



colnames(children)[3]<-"age_months"
colnames(children)[2]<-"sex"
colnames(children)[1]<-"participant_id"
colnames(children)[247]<-"age_mother"
children<-children[,c(1,7,2,3:ncol(children))]
children<-children[,c(-8)]
pca_ch<-children[,c(1,8:142)]

which(apply(pca_ch[,c(-1)], 2, var, na.rm=T)==0) 
pca_ch<-pca_ch[,c(-5,-6,-24,-26,-27,-29,-30,-31,-32,-73,-75,-85,-101,-102,-129,-131,-132,-134,-135)]

nonpca_ch<-children[,c(1,215:243)]
#calculation of diversity indices 
pca_ch<-pca_ch%>%mutate(total_grams_per_day = rowSums(pca_ch[,-1], na.rm = T))
pca_ch_wi<-pca_ch

pca_ch_wi[,2:117]<-pca_ch[,2:117]/pca_ch$total_grams_per_day

pca_ch_wi<-pca_ch_wi%>% mutate(simpson= 1 - rowSums(pca_ch_wi[,2:117]^2, na.rm = T))
pca_ch_wi<-pca_ch_wi%>% mutate(entropy= rowSums(pca_ch_wi[,2:117]*log(1/pca_ch_wi[,2:117]), na.rm = T))


#calculate food variety scode
fvs_ch<-children[,c(1,8:142)]

fvs_ch[, 2:136] <- ifelse(fvs_ch[, 2:136] > 0, 1, 0)
fvs_ch<-fvs_ch%>%mutate(food_variety_score= rowSums(fvs_ch[,2:136], na.rm = T))


#create a temp file to store values of indices creaed in order to combine them later into one data frame
temp1<-pca_ch_wi[,c(1,119,120)]
temp2<-fvs_ch[,c(1,137)]
temp3<-ch_dds[,c(1,2)] 
temp4<-left_join(temp1,temp2,by=c("participant_id"="participant_id"))
diversity_indices_ch<-left_join(temp4,ch_dds,by=c("participant_id"="participant_id"))
d_cor<-cor(diversity_indices[,2:5], use = "pairwise.complete.obs")
diversity_indices_ch<-temp4

ddch<-diversity_indices_ch%>%
  

##We will calculate Jaccard dissimilarity in the next section for measure diversity of food groups
nutrient_matrix_cu5<-read.csv2("C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/HD4A_Baseline_Kenya/nutrient_data_children_u5.csv")
food_group_jac_ch<-nonpca_ch
colnames(food_group_jac_ch)=gsub("gd","day",colnames(food_group_jac_ch)) #renaming columns to match names from nutrient matrix for children 
colnames(food_group_jac_ch)=gsub("1_day","_day",colnames(food_group_jac_ch))
food_group_jac_ch<-food_group_jac_ch%>%rename(potatoes_group_day=potatoes_day)
food_group_jac_ch<-food_group_jac_ch%>%rename(dairy_prodcuts_day=dairy_products_day)
food_group_jac_ch<-food_group_jac_ch%>%rename(roots_tubers_plantain_day=roots_tubers_day)
food_group_jac_ch<-food_group_jac_ch%>%rename(soda_juices_day=sodas_juices_day)
food_group_jac_ch<-food_group_jac_ch%>%rename(cookings_fat_day=cooking_fats_day)
food_group_jac_ch<-food_group_jac_ch%>%rename(vegetables_soups_stews_sauces_day=vegetable_soups_stews_sauces_day)

df_nut<-nutrient_matrix_cu5[,c(1,2,7,8,13)]
df_nut<-df_nut%>%mutate(df_nut[,c(3:5)]/1000) ###these nutrients are in milligrams (10^-3)
correct_order <- df_nut$food_group_day
food_group_jac_ch<-food_group_jac_ch%>%select(participant_id,all_of(correct_order))
food_mat<-food_group_jac_ch%>%select(-participant_id)%>%as.matrix
nu_mat<-df_nut%>%select(-food_group_day)%>%as.matrix()
total_grams_per_food <- colSums(food_mat)
total_nutrient_matrix_ch <- diag(total_grams_per_food) %*% nu_mat

food_group_labels <- c(
  "whole_grain_bread_cereals_day" = "Whole Grain Bread & Cereals",
  "white_bread_cereals_day" = "White Bread Cereals",
  "vegetarian_mixed_dishes_day" = "Vegetarian Mixed Dishes",
  "vegetables_day" = "Vegetables",
  "sweet_spreads_day" = "Sweet Spreads",
  "soda_juices_day" = "Soda Juices",
  "roots_tubers_plantain_day" = "Roots, Tubers & Plantain",
  "potatoes_group_day" = "Potatoes",
  "legumes_day" = "Legumes",
  "vegetables_soups_stews_sauces_day" = "Vegetable Soups & Stews",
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

rownames(total_nutrient_matrix_ch) <- df_nut$food_group_day
rownames(total_nutrient_matrix_ch) <- food_group_labels[rownames(total_nutrient_matrix_ch)]

food_dist_ch <- vegdist(total_nutrient_matrix_ch, method = "jaccard")
food_dist_matrix_ch <- as.matrix(food_dist_ch)

jaccard_distance_ado<-
  write.csv2(food_dist_matrix_ch,"C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Manuscript/jaccard_matrix_ch.csv")

jvalue_ch<-as.vector(food_dist_ch)
mean(jvalue_ch)
sd(jvalue_ch)
pheatmap(
  food_dist_matrix_ch,
  clustering_method = "average",
  main = "Jaccard Dissimilarity Between Food Items",
  color = colorRampPalette(c("navy", "white", "firebrick3"))(200),
  border_color = NA,
  angle_col = 45,
  height = 20,
  width = 10,
)


hc<-hclust(food_dist_ch,method = "average")

dend_ch <- as.dendrogram(hc)

dend_ch %>%
  set("branches_k_color", k = 4) %>%    # change k to your number of clusters
  set("labels_cex", 0.6) %>%            # label size, reduce if many items
  set("branches_lwd", 1.5) %>%          # branch line width
  plot(main = "Food Groups by Jaccard Distance - Children U5",
       horiz = T) 




plot(hc, main = "Hierarchical clustering on food groups (Jaccard dissimilarity)",xlab = "",ylab = "",cex=0.9)
rect.hclust(hc, k = 3, border = "red")

dend <- as.dendrogram(hc)

plot(
  dend,
  main = "Circular Dendrogram of Food Groups",
  type = "rectangle"
)



######understanding hclust#####
#install.packages("installr")
hcy <- hclust(dist(USArrests), "ave")
plot(hcy)  

write.csv2(children, "C:/Users/localuser/Documents/Doktorarbeit_Bonn/Objective_II/Analysis_paperII/cc.csv")






########Here is the code for nutrient adequacy#####

long <- food_group_jac |>                           
  pivot_longer(-participant_id, names_to = "food_group_day", values_to = "grams") 


long<-left_join(long, df_nut, by=c("food_group_day"="food_group_day"))


long<-long|>pivot_longer(-c(participant_id,food_group_day,grams), names_to = "nutrient",values_to = "per_gram")


long<-long|>mutate(amount=grams*per_gram)
