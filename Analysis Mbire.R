#' ---
#' title: "Mbire AE-I typology of practices"
#' author: "Frédéric Baudron"
#' date: "September 25th, 2025"
#' ---


# CLEAR ENVIRONMENT-------------------------------------------------------------

rm(list = ls())


# LOADING NECESSARY PACKAGES----------------------------------------------------

library(cluster)
library(gtsummary)
library(randomForest)
library(tidyr)
library(ggplot2)
library(ggthemes)
library(dplyr)
library(forcats)
library(FactoMineR)
library(factoextra)
library(openxlsx)
library(rstatix)
library(multcompView)
library(forcats)
library(RColorBrewer)
library(GGally)
library(car)
library(broom)


# SETTING UP THE DIRECTORY & LOADING THE DATA-----------------------------------

setwd('D:\\Mes Donnees\\1. Cirad\\7. AE-I\\Typology\\')

data = read.csv("Data\\DATA WITH DISTRICT.csv")

data = subset(data, subset = district == "Mbire")


# DATA MANIPULATION-------------------------------------------------------------

data$prop_fallow = data$fallow * 100/ (data$cropped_area + data$fallow + 0.001)

data$prop_non_cereals = (data$legumes + data$other) * 100 /
  (data$maize + data$small_grains + data$legumes + data$other+ 0.001)

names(data)[31] = "bee_hives"
names(data)[32] = "fish_pond"

data$fish_pond = as.numeric(data$fish_pond == "Yes")

names(data)[34] = "ind_garden"
names(data)[35] = "com_garden"
names(data)[36] = "own_prod"
names(data)[37] = "inc_source"


data$fertilizers = data$Basal.fertilizer + data$Top.dressing.fertilizer
data$amendments = data$Manure + data$Compost

data$bee_hives = ifelse(data$bee_hives > 0, 1, 0)

data$eq_value = 10000 * data$nb_of_tractors + 2000 * data$nb_of_two_wheel_tractors +
  100 * data$nb_of_ploughs + 150 * data$nb_of_cultivators + 500 * data$nb_of_scotchcarts +
  50 * data$nb_of_wheelbarows + 50 * data$nb_of_solar_panels +
  300 * data$nb_of_motorized_grinding_mill

data$inc_source = ifelse(data$inc_source %in% c("Artisan", "Pension", "Remittances",
                         "Salary or wages", "Smallscale mining", "Trade"), "Other",
                         data$inc_source)

data$own_prod = as.numeric(data$own_prod == "Own production")


typo = data[, c(1:3, 40:71)]


# MULTIPLE CORRESPONDENCE ANALYSIS----------------------------------------------

# Convert all character columns to factors for MCA
typo[, -c(1:3)] = lapply(typo[, -c(1:3)], function(x) if(is.character(x)) factor(x) else x)

# Run MCA
mca_adopt = MCA(typo[, -c(1:3)], graph = FALSE)

# PAM clustering on MCA coordinates (using all MCA dimensions)
mca_coords = mca_adopt$ind$coord
sil_width = numeric(5)
for (k in 3:5) {
  pam_fit = pam(dist(mca_coords), k = k)
  sil_width[k] = pam_fit$silinfo$avg.width
}
best_k = which.max(sil_width[3:5]) + 2
final_pam = pam(mca_coords, k = best_k)

# Add cluster membership to data
typo$Type = factor(final_pam$clustering)

typo$Type = ifelse(typo$Type == "1", "Type 1",
                   ifelse(typo$Type == "2", "Type 2", "Type 3"))

typo$Type = as.factor(typo$Type)

# write.xlsx(typo[, c(1, 36)], "Typology adoption - Mbire.xlsx", rowNames = F)


# % variance explained by each axis
eig_vals = mca_adopt$eig
eig_vals[, 2]  # column 2 is % inertia

# Cumulative variance
cumsum(eig_vals[, 2])


plot_mca_adopt = fviz_mca_biplot(mca_adopt, geom.ind = "point", alpha.ind = 0.5,
                               habillage = typo$Type, addEllipses = TRUE, 
                               geom.var = "text", col.var = "black",  
                               palette = "Set2",
                               select.var = list(contrib = 20), repel = TRUE) +
  theme_bw() + ggtitle("A") +
  theme(plot.title = element_text(size = 18, face = "bold"),
        axis.text = element_text(size = 12),
        axis.title = element_text(size = 14, face = "bold"),
        legend.title = element_blank(),
        legend.text = element_text(size = 12),
        plot.margin = margin(10, 10, 10, 10))

plot_mca_adopt

# ggsave("Outputs adoption typology//MCA types & practices - Mbire.png", units = "cm", width = 22, height = 20, dpi = 320)
# saveRDS(plot_mca_adopt, file = "Outputs adoption typology//MCA types & practices - Mbire.rds")


# INTERPRETATION OF THE ADOPTION TYPES------------------------------------------

data = merge(data, typo[, c(1, 36)], by = "ID")


# TABLE & FIGURE

tbl = data[, c(40:71, 98)] %>%
  tbl_summary(
    by = Type,
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     all_categorical() ~ "{p}%"),
    missing = "no",
    digits = all_continuous() ~ 1,
    label = list(Quality.certified.seeds ~ "Quality certified seeds",
                 Community.seed.banks ~ "Community seed banks",
                 Drought.tolerant.varieties ~ "Drought tolerant varieties",
                 Small.grains ~ "Small grains",
                 Early.planting ~ "Early planting",
                 Crop.rotation ~ "Crop rotation",
                 Intercropping ~ "Intercropping",
                 Cover.crops ~ "Cover crops",
                 Mulching ~ "Mulching",
                 Integrated.pest.management ~ "Integrated pest management",
                 Compost.and.or.manure ~ "Compost and/or manure",
                 Drip..and.or.micro.irrigation.market ~ "Drip and/or micro irrigation",
                 Optimum.plant.density ~ "Optimum plant density",
                 Tree.planting.on.farm ~ "Tree planting on-farm",
                 Tree.retention..natural.regeneration..on.farm ~ "Tree retention on-farm",
                 Improved.livestock.breed ~ "Improved livestock breed",
                 Improved.animal.shelter ~ "Improved animal shelter",
                 Water.infrastructure ~ "Water infrastructure",
                 Routine.vaccination ~ "Routine vaccination",
                 Home.vaccination ~ "Home vaccination",
                 Castration ~ "Castration",
                 Deworming ~ "Deworming",
                 Dipping ~ "Dipping",
                 Home.spraying ~ "Home spraying",
                 Paravet ~ "Paravet",
                 Homemade.animal.feed ~ "Homemade animal feed",
                 Fodder.production ~ "Fodder production",
                 Fodder.preservation ~ "Fodder preservation",
                 Survival.feeding ~ "Survival feeding",
                 Commercial.feed ~ "Commercial feed",
                 Artificial.insemination ~ "Artificial insemination",
                 Pen.fattening ~ "Pen fattening"))%>%
  add_p(test = list(all_continuous() ~ "kruskal.test",
                    all_categorical() ~ "chisq.test"))%>%
  add_overall() 

tbl

# write.xlsx(tbl, "Outputs adoption typology\\Interpretation farm types - Mbire.xlsx", rowNames = T)

# Global Chi-squared test
chi_res = chisq.test(table(data$Pen.fattening, data$Type))
chi_res

# If significant, build pairwise p-value matrix
if (chi_res$p.value < 0.05) {
  types = levels(data$Type)
  tbl = table(data$Pen.fattening, data$Type)
  
  # Initialize matrix
  p_mat = matrix(1, nrow = length(types), ncol = length(types),
                 dimnames = list(types, types))
  
  # Pairwise Fisher exact tests
  for (i in 1:(length(types)-1)) {
    for (j in (i+1):length(types)) {
      sub_tbl = tbl[, c(types[i], types[j]), drop = FALSE]
      test = fisher.test(sub_tbl)
      p_mat[i, j] = test$p.value
      p_mat[j, i] = test$p.value
    }
  }
  
  # Compact letter display
  letters = multcompLetters(p_mat)$Letters
  letters
}


# MCA variable contributions (%)
var_contrib = mca_adopt$var$contrib  

# Sum contributions across all MCA axes (used for clustering)
total_contrib = rowSums(var_contrib)

# Sort variables by overall contribution
top_vars = sort(total_contrib, decreasing = TRUE)

# Top 20 most contributing variables
top20_vars = head(top_vars, 20)

top20_df = data.frame(Variable = names(top20_vars),
  Contribution = as.numeric(top20_vars))

top20_df$Variable

# Define agroecological practices
agro_practices = c(
  "Community.seed.banks_Yes",
  "Intercropping_Yes",
  "Fodder.production_Yes",
  "Fodder.preservation_Yes",
  "Tree.retention..natural.regeneration..on.farm_Yes",
  "Small.grains_No",
  "Crop.rotation_No",
  "Survival.feeding_Yes",
  "Crop.rotation_Yes")

# Add a column identifying agroecological practices
top20_df = top20_df %>%
  mutate(Category = ifelse(Variable %in% agro_practices, 
                           "Agroecological practices", 
                           "Other practices"))

labels = c(
  Community.seed.banks_Yes = "Community seed banks (Yes)",
  Improved.animal.shelter_Yes = "Improved animal shelter (Yes)",
  Intercropping_Yes = "Intercropping (Yes)",
  Fodder.production_Yes = "Fodder production (Yes)",
  Drought.tolerant.varieties_No = "Drought tolerant varieties (No)",
  Fodder.preservation_Yes = "Fodder preservation (Yes)",
  Optimum.plant.density_No = "Optimum plant density (No)",
  Pen.fattening_Yes = "Pen fattening (Yes)",
  Tree.retention..natural.regeneration..on.farm_Yes = "Tree retention on-farm (Yes)",
  Small.grains_No = "Small grains (No)",
  Paravet_Yes = "Paravet (Yes)",
  Castration_Yes = "Castration (Yes)",
  Crop.rotation_No = "Crop rotation (No)",
  Improved.livestock.breed_Yes = "Improved livestock breed (Yes)",
  Survival.feeding_Yes = "Survival feeding (Yes)",
  Commercial.feed_Yes = "Commercial feed (Yes)",
  Routine.vaccination_Yes = "Routine vaccination (Yes)",
  Deworming_Yes = "Deworming (Yes)",
  Crop.rotation_Yes = "Crop rotation (Yes)",
  Quality.certified.seeds_No = "Quality certified seeds (No)")

# Replace with labels if available
top20_df$Label = ifelse(top20_df$Variable %in% names(labels),
                      labels[top20_df$Variable],
                      top20_df$Variable)

# Sort variables by importance
top20_df = top20_df %>%
  arrange(desc(Contribution)) %>%
  mutate(Label = fct_reorder(Label, Contribution))


plot_imp = ggplot(top20_df, aes(x = Label, y = Contribution)) +
  geom_col(aes(fill = Category)) +
  coord_flip() +
  theme_bw() +
  scale_fill_brewer(palette = "Set2") +
  ggtitle("A") + ylab("Contribution (%)") +
  theme(plot.title = element_text(size = 18, face = "bold"),
        axis.text = element_text(size = 12),
        axis.title.x = element_text(size = 14, face = "bold", margin = margin(10, 0, 0, 0)),
        axis.title.y = element_blank(),
        legend.position = c(0.7, 0.3), legend.justification = c(0.7, 0.3),
        legend.background = element_rect(color = "black"),
        legend.title = element_text(size = 14, face = "bold"),
        legend.text = element_text(size = 12),
        plot.margin = margin(10, 10, 10, 10))

plot_imp

# ggsave("Outputs adoption typology//Contributions MCA - Mbire.png", units = "cm", width = 30, height = 20, dpi = 320)
# saveRDS(plot_imp, file = "Outputs adoption typology//Contributions MCA - Mbire.rds")


# MOST REPRESENTATIVE FARMS FROM EACH TYPE

medoid_idx = final_pam$id.med       # row numbers in pco_var / typo
rep_farms = typo[medoid_idx, ]      # select from the same dataset used for clustering
rep_farms$Type = final_pam$clustering[medoid_idx]  # assign cluster numbers

rep_farms$Type = ifelse(rep_farms$Type == "1", "Type 1",
                   ifelse(rep_farms$Type == "2", "Type 2", "Type 3"))

rep_farms = merge(rep_farms[, c(1, 36)], data, by = c("ID", "Type"), all.x = TRUE)

rep_farms = rep_farms[, c(2, 41:72, 5:7, 11, 98, 23:24, 95:96, 83:84, 29:33, 35:40, 75, 88, 91)]

rep_farms = arrange(rep_farms, Type)

rownames(rep_farms) = rep_farms$Type

rep_farms = t(rep_farms[, -c(1)])

rownames(rep_farms)

labels = c(
  Quality.certified.seeds = "Quality certified seeds",
  Community.seed.banks = "Community seed banks",
  Drought.tolerant.varieties = "Drought tolerant varieties",
  Small.grains = "Small grains",
  Early.planting = "Early planting",
  Crop.rotation = "Crop rotation",
  Intercropping = "Intercropping",
  Cover.crops = "Cover crops",
  Mulching = "Mulching",
  Integrated.pest.management = "Integrated pest management",
  Compost.and.or.manure = "Compost and/or manure",
  Drip..and.or.micro.irrigation.market = "Drip and/or micro irrigation",
  Optimum.plant.density = "Optimum plant density",
  Tree.planting.on.farm = "Tree planting on-farm",
  Tree.retention..natural.regeneration..on.farm = "Tree retention on-farm",
  Improved.livestock.breed = "Improved livestock breed",
  Improved.animal.shelter = "Improved animal shelter",
  Water.infrastructure = "Water infrastructure",
  Routine.vaccination = "Routine vaccination",
  Home.vaccination = "Home vaccination",
  Castration = "Castration",
  Deworming = "Deworming",
  Dipping = "Dipping",
  Home.spraying = "Home spraying",
  Paravet = "Paravet",
  Homemade.animal.feed = "Homemade animal feed",
  Fodder.production = "Fodder production",
  Fodder.preservation = "Fodder preservation",
  Survival.feeding = "Survival feeding",
  Commercial.feed = "Commercial feed",
  Artificial.insemination = "Artificial insemination",
  Pen.fattening = "Pen fattening",
  age_hhh =  "Age of the head of the household",
  sex_hhh =  "Female-headed households",
  edu_hhh =  "Education of the head of the household higher than primary",
  family_size =  "Family size",
  eq_value =  "Equipment value (USD)",
  cropped_area =  "Total cropped area (ha)",
  fallow = "Fallow land (ha)",
  prop_non_cereals =  "Non-cereal crops (% total cropped area)",
  fertilizers =  "Total fertilizer used (kg)",
  Manure =  "Total manure used (kg)",
  Compost =  "Total compost used (kg)",
  cattle =  "Cattle (n)",
  small_rum =  "Small ruminants (n)",
  poultry =  "Poultry (n)",
  bee_hives =  "Bee keeping",
  fish_pond =  "Owning a fish pond",
  ind_garden =  "Owning an individual garden",
  com_garden =  "Having access to a communal garden",
  own_prod =  "Own production as main source of food",
  inc_source =  "Main source of income",
  food_security = "Proportion of the year being food secured",
  hdds =  "24H household dietary diversity score (0-12)",
  tot_div =  "Total farm diversity (n species)",
  cereals =  "Total cereal production (kg/yr)",
  offtake =  "Total livestock offtake (TLU/yr)")

rownames(rep_farms) = labels

# write.xlsx(rep_farms, "Outputs adoption typology\\Representative farms adoption - Mbire.xlsx", rowNames = T)


tbl = data[, c(98, 4:6, 10, 97, 22:23, 94:95, 82:83, 28:32, 34:39, 74, 87, 90)] %>%
  tbl_summary(
    by = Type,
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     all_categorical() ~ "{p}%"),
    type = list(hdds ~ "continuous"),
    digits = all_continuous() ~ 1,
    label = list(age_hhh ~  "Age of the head of the household",
                 sex_hhh ~  "Female-headed households",
                 edu_hhh ~  "Education of the head of the household higher than primary",
                 family_size ~  "Family size",
                 eq_value ~  "Equipment value (USD)",
                 cropped_area ~  "Total cropped area (ha)",
                 fallow ~ "Fallow land (ha)",
                 prop_non_cereals ~  "Non-cereal crops (% total cropped area)",
                 fertilizers ~  "Total fertilizer used (kg)",
                 Manure ~  "Total manure used (kg)",
                 Compost ~  "Total compost used (kg)",
                 cattle ~  "Cattle (n)",
                 small_rum ~  "Small ruminants (n)",
                 poultry ~  "Poultry (n)",
                 bee_hives ~  "Bee keeping",
                 fish_pond ~  "Owning a fish pond",
                 ind_garden ~  "Owning an individual garden",
                 com_garden ~  "Having access to a communal garden",
                 own_prod ~  "Own production as main source of food",
                 inc_source ~  "Main source of income",
                 food_security ~ "Proportion of the year being food secured",
                 hdds ~  "24H household dietary diversity score (0-12)",
                 tot_div ~  "Total farm diversity (n species)",
                 cereals ~  "Total cereal production (kg/yr)",
                 offtake ~  "Total livestock offtake (TLU/yr)"))%>%
  add_p(test = list(all_continuous() ~ "kruskal.test",
                    all_categorical() ~ "chisq.test"))%>%
  add_overall() 

tbl

# write.xlsx(tbl, "Outputs adoption typology\\Characteristics farm types - Mbire.xlsx", rowNames = T)


# CONTINUOUS VARIABLES

# Kruskal-Wallis test
kruskal.test(offtake ~ Type, data = data)

# Dunn post-hoc with Bonferroni
dunn_res = dunn_test(offtake ~ Type, data = data, p.adjust.method = "bonferroni")

# Create pairwise p-value matrix
pw = dunn_res %>%
  select(group1, group2, p.adj)

# Initialize matrix
types = levels(data$Type)
p_mat = matrix(1, nrow = length(types), ncol = length(types), dimnames = list(types, types))

# Fill matrix with Dunn p-values
for(i in 1:nrow(pw)) {
  g1 = pw$group1[i]
  g2 = pw$group2[i]
  p_mat[g1, g2] = pw$p.adj[i]
  p_mat[g2, g1] = pw$p.adj[i]
}

# Generate compact letter display
letters = multcompLetters(p_mat)$Letters
letters


# CATEGORICAL VARIABLES

# Global Chi-squared test
chi_res = chisq.test(table(data$inc_source, data$Type))
chi_res

# If significant, build pairwise p-value matrix
if (chi_res$p.value < 0.05) {
  types = levels(data$Type)
  tbl = table(data$inc_source, data$Type)
  
  # Initialize matrix
  p_mat = matrix(1, nrow = length(types), ncol = length(types),
                 dimnames = list(types, types))
  
  # Pairwise Fisher exact tests
  for (i in 1:(length(types)-1)) {
    for (j in (i+1):length(types)) {
      sub_tbl = tbl[, c(types[i], types[j]), drop = FALSE]
      test = fisher.test(sub_tbl)
      p_mat[i, j] = test$p.value
      p_mat[j, i] = test$p.value
    }
  }
  
  # Compact letter display
  letters = multcompLetters(p_mat)$Letters
  letters
}


# RANDOM FOREST

data$Type = as.factor(data$Type)

rf_type = randomForest(Type ~ ., data = data[, c(98, 4:6, 10, 97, 22:23, 94:95, 82:83, 28:32, 34:39, 74, 87, 90)], ntree = 1500)
print(rf_type)

cm = rf_type$confusion
cm_df = as.data.frame(cm)

# write.xlsx(cm_df, "Outputs adoption typology//Confusion matrix - Mbire.xlsx", row.names = TRUE)

importance(rf_type)

imp_df = as.data.frame(importance(rf_type))
imp_df$Variable = row.names(imp_df)

labels = c(
  age_hhh = "Age of the head of the household",
  sex_hhh = "Female-headed households",
  edu_hhh = "Education of the head of the household higher than primary",
  family_size = "Family size",
  eq_value = "Equipment value (USD)",
  cropped_area = "Total cropped area (ha)",
  fallow = "Fallow land (ha)",
  prop_non_cereals = "Non-cereal crops (% total cropped area)",
  fertilizers = "Total fertilizer used (kg)",
  Manure = "Total manure used (kg)",
  Compost = "Total compost used (kg)",
  cattle = "Cattle (n)",
  small_rum = "Small ruminants (n)",
  poultry = "Poultry (n)",
  bee_hives = "Bee keeping",
  fish_pond = "Owning a fish pond",
  ind_garden = "Owning an individual garden",
  com_garden = "Having access to a communal garden",
  own_prod = "Own production as main source of food",
  inc_source = "Main source of income",
  food_security = "Proportion of the year being food secured",
  hdds = "24H household dietary diversity score (0-12)",
  tot_div = "Total farm diversity (n species)",
  cereals = "Total cereal production (kg/yr)",
  offtake = "Total livestock offtake (TLU/yr)")


# Variable importance

# Replace with labels if available
imp_df$Label = ifelse(imp_df$Variable %in% names(labels),
                      labels[imp_df$Variable],
                      imp_df$Variable)

# Sort variables by importance
imp_df = imp_df %>%
  arrange(desc(MeanDecreaseGini)) %>%
  mutate(Label = fct_reorder(Label, MeanDecreaseGini))

# ggplot2 version
plot_imp = ggplot(imp_df, aes(x = Label, y = MeanDecreaseGini)) +
  geom_col(fill = "#66C2A5") +
  coord_flip() +
  theme_bw() +
  ggtitle("A") + ylab("Mean Decrease in Accuracy") +
  theme(plot.title = element_text(size = 18, face = "bold"),
        axis.text = element_text(size = 12),
        axis.title.x = element_text(size = 14, face = "bold", margin = margin(10, 0, 0, 0)),
        axis.title.y = element_blank(),
        plot.margin = margin(10, 10, 10, 10))

plot_imp

# ggsave("Outputs adoption typology//Variable importane - Mbire.png", units = "cm", width = 30, height = 20, dpi = 320)
# saveRDS(plot_imp, file = "Outputs adoption typology//Variable importane - Mbire.rds")


# BUBLLE CHART

imp = data[, c(98, 40:71)]

imp[, -c(1)] = lapply(imp[, -c(1)], function(x) as.numeric(x == "Yes"))

names(imp) = c("Type", "Quality certified seeds", "Community seed banks", "Drought tolerant varieties",
                   "Small grains", "Early planting", "Crop rotation", "Intercropping",
                   "Cover crops", "Mulching", "Integrated pest management", "Compost and/or manure",
                   "Drip- and/or micro-irrigation", "Optimum plant density", "Tree planting on-farm",
                   "Tree retention on-farm", "Improved livestock breed", "Improved animal shelter",
                   "Water infrastructure", "Routine vaccination", "Home vaccination", "Castration",
                   "Deworming", "Dipping", "Home spraying", "Paravet", "Homemade animal feed",
                   "Fodder production", "Fodder preservation", "Survival feeding", "Commercial feed",
                   "Artificial insemination", "Pen fattening")

imp_long = imp %>%
  pivot_longer(-Type, names_to = "practice", values_to = "adopt")

imp_long = imp_long %>%
  group_by(Type, practice) %>%
  summarise_each(funs(mean))

imp_long$adopt = round(imp_long$adopt * 100, 1)

names(imp_long) = c("Type", "Practice", "Percentage")

# Define agroecological practices
agro_practices = c(
  "Community seed banks",
  "Small grains",
  "Crop rotation",
  "Intercropping",
  "Cover crops",
  "Mulching",
  "Integrated pest management",
  "Compost and/or manure",
  "Tree planting on-farm",
  "Tree retention on-farm",
  "Homemade animal feed",
  "Fodder production",
  "Fodder preservation",
  "Survival feeding")

# Add a column identifying agroecological practices
imp_long = imp_long %>%
  mutate(Category = ifelse(Practice %in% agro_practices, 
                           "Agroecological practices", 
                           "Other practices"))


# Reorder practices by mean adoption across types
imp_long$Practice = fct_reorder(imp_long$Practice, imp_long$Percentage, .fun = mean)

plot = ggplot(imp_long, aes(x = Practice, y = Type)) +
  geom_point(aes(size = Percentage, fill = Category), 
             shape = 21, color = "black", alpha = 0.7) +
  geom_text(aes(label = Percentage), size = 3, fontface  = "bold") +
  scale_size_continuous(range = c(5, 20), limits = c(0, 100)) +
  scale_fill_brewer(palette = "Set2") +
  theme_few() + ggtitle("A") + xlab("Practices") +
  coord_flip() +
  theme(plot.title = element_text(size = 18, face = "bold"),
        axis.text.x = element_text(size = 14, face = "bold"),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, face = "bold", margin = margin(0, 10, 0, 0)),
        legend.position = "none",
        plot.margin = margin(10, 10, 10, 10))

plot

# ggsave("Outputs adoption typology//Practices - Mbire.png", units = "cm", width = 15, height = 35, dpi = 320)
# saveRDS(plot, file = "Outputs adoption typology//Practices - Mbire.rds")


# GGPAIR------------------------------------------------------------------------

# Ensure Type is factor
data$Type = as.factor(data$Type)

# Variables to include
vars = c("tot_div", "eq_value", "cropped_area", "TLU",
          "cereals", "offtake", "food_security", "hdds")

# Prepare dataframe
safe_numeric = function(x) {
  if (is.factor(x)) as.numeric(as.character(x))
  else suppressWarnings(as.numeric(x))
}

dfp = data %>%
  select(all_of(vars), Type) %>%
  mutate(across(all_of(vars), safe_numeric)) %>%
  filter(
    eq_value <= 5000,
    cropped_area <= 8,
    offtake <= 6,
    TLU <= 75) %>%
  filter(complete.cases(.))

# Color palette
n_types = length(levels(dfp$Type))
pal = brewer.pal(max(3, n_types), "Set2")

# Scatterplots with ONE dashed total-population trend line
my_smooth = function(data, mapping, ...) {
  xvar = as_label(mapping$x)
  yvar = as_label(mapping$y)
  
  ggplot(data = data, mapping = mapping) +
    geom_point(alpha = 0.6, size = 1.5) +
    geom_smooth(
      data = dfp,
      aes_string(x = xvar, y = yvar),
      method = "lm", se = FALSE,
      color = "black", linetype = "dashed", linewidth = 0.6, inherit.aes = FALSE) +
    theme_bw()
}

# Correlation panel with Pearson r and p-value
my_cor = function(data, mapping, ...) {
  xvar = as_label(mapping$x)
  yvar = as_label(mapping$y)
  x = dfp[[xvar]]
  y = dfp[[yvar]]
  
  test = tryCatch(cor.test(x, y, method = "pearson"), error = function(e) NULL)
  if (!is.null(test)) {
    r = test$estimate
    p = test$p.value
    p_label = ifelse(p < 0.001, "p < 0.001",
                      ifelse(p < 0.05, "p < 0.05",
                             ifelse(p < 0.01, "p < 0.01",
                                    sprintf("p = %.3f", p))))
    label = sprintf("r = %.2f\n%s", r, p_label)
  } else {
    label = "NA"
  }
  
  ggplot(data.frame(x = 0.5, y = 0.5, label = label)) +
    geom_text(aes(x, y, label = label), size = 4, fontface = "bold") +
    theme_void()
}

# Density plots (one per Type, with legend)
my_density = function(data, mapping, ...) {
  ggplot(data = data, mapping = mapping) +
    geom_density(aes(fill = Type, colour = Type), alpha = 0.5, adjust = 1) +
    theme_bw() +
    theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank())
}

# Labels
var_labels = c(
  tot_div = "Total diversity",
  eq_value = "Equipment value",
  cropped_area = "Cropped area",
  TLU = "Livestock",
  cereals = "Cereal production",
  offtake = "Livestock offtake",
  food_security = "Food security",
  hdds = "Dietary diversity")

# Build ggpairs 
p_pair = ggpairs(
  dfp,
  columns = 1:length(vars),
  mapping = aes(color = Type, fill = Type),
  lower = list(continuous = wrap(my_smooth)),
  diag  = list(continuous = wrap(my_density)),
  upper = list(continuous = wrap(my_cor)),
  columnLabels = var_labels,
  legend = 1) + 
  scale_color_brewer(palette = "Set2") +
  scale_fill_brewer(palette = "Set2") +
  theme_bw() +
  theme(
    plot.title = element_blank(),
    legend.position = "right",
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    axis.text = element_text(size = 8),
    plot.margin = margin(10, 10, 10, 10))

p_pair

ggsave("Outputs adoption typology//Pair plot - Mbire.png", units = "cm", width = 30, height = 25, dpi = 320)
# saveRDS(p_pair, file = "Outputs adoption typology//Pair plot - Mbire.rds")


# IMPACT OF PRACTICES ON PERFORMANCE INDICATORS---------------------------------

data$log_cerea_prod = log(data$cereals + 1)

M1 = glm(log_cerea_prod ~ 
           cropped_area + TLU + eq_value +
           Quality.certified.seeds + Community.seed.banks + Drought.tolerant.varieties + Small.grains +
           Early.planting + Crop.rotation + Intercropping + Cover.crops + Mulching +                                   
           Integrated.pest.management + Compost.and.or.manure + Drip..and.or.micro.irrigation.market +
           Optimum.plant.density + Tree.planting.on.farm + Tree.retention..natural.regeneration..on.farm +
           Improved.livestock.breed +  Improved.animal.shelter + Water.infrastructure + Routine.vaccination +
           Home.vaccination + Castration + Deworming + Dipping + Home.spraying + Paravet + Homemade.animal.feed +                             
           Fodder.production + Fodder.preservation + Survival.feeding + Commercial.feed +                            
           Artificial.insemination + Pen.fattening,
         data = data, family = gaussian())

summary(M1)

# write.xlsx(tidy(M1), "Outputs adoption typology//Model cereal production - Mbire.xlsx", rowNames = F)

vif(lm(log_cerea_prod ~ cropped_area + TLU + eq_value +
          Quality.certified.seeds + Community.seed.banks + Drought.tolerant.varieties + Small.grains +
          Early.planting + Crop.rotation + Intercropping + Cover.crops + Mulching +                                   
          Integrated.pest.management + Compost.and.or.manure + Drip..and.or.micro.irrigation.market +
          Optimum.plant.density + Tree.planting.on.farm + Tree.retention..natural.regeneration..on.farm +
          Improved.livestock.breed +  Improved.animal.shelter + Water.infrastructure + Routine.vaccination +
          Home.vaccination + Castration + Deworming + Dipping + Home.spraying + Paravet + Homemade.animal.feed +                             
          Fodder.production + Fodder.preservation + Survival.feeding + Commercial.feed +                            
          Artificial.insemination + Pen.fattening,
        data = data))


data$log_offtake = log(data$offtake + 1)

M2 = glm(log_offtake ~ 
           cropped_area + TLU + eq_value +
           Quality.certified.seeds + Community.seed.banks + Drought.tolerant.varieties + Small.grains +
           Early.planting + Crop.rotation + Intercropping + Cover.crops + Mulching +                                   
           Integrated.pest.management + Compost.and.or.manure + Drip..and.or.micro.irrigation.market +
           Optimum.plant.density + Tree.planting.on.farm + Tree.retention..natural.regeneration..on.farm +
           Improved.livestock.breed +  Improved.animal.shelter + Water.infrastructure + Routine.vaccination +
           Home.vaccination + Castration + Deworming + Dipping + Home.spraying + Paravet + Homemade.animal.feed +                             
           Fodder.production + Fodder.preservation + Survival.feeding + Commercial.feed +                            
           Artificial.insemination + Pen.fattening,
         data = data, family = gaussian())

summary(M2)

# write.xlsx(tidy(M2), "Outputs adoption typology//Model livestock offtake - Mbire.xlsx", rowNames = F)


data$food_security = 12 * data$food_security

M3 = glm(food_security ~ 
           cropped_area + TLU + eq_value +
           Quality.certified.seeds + Community.seed.banks + Drought.tolerant.varieties + Small.grains +
           Early.planting + Crop.rotation + Intercropping + Cover.crops + Mulching +                                   
           Integrated.pest.management + Compost.and.or.manure + Drip..and.or.micro.irrigation.market +
           Optimum.plant.density + Tree.planting.on.farm + Tree.retention..natural.regeneration..on.farm +
           Improved.livestock.breed +  Improved.animal.shelter + Water.infrastructure + Routine.vaccination +
           Home.vaccination + Castration + Deworming + Dipping + Home.spraying + Paravet + Homemade.animal.feed +                             
           Fodder.production + Fodder.preservation + Survival.feeding + Commercial.feed +                            
           Artificial.insemination + Pen.fattening,
         data = data, family = poisson())

summary(M3)

# write.xlsx(tidy(M3), "Outputs adoption typology//Model food security - Mbire.xlsx", rowNames = F)


M4 = glm(hdds ~ 
           cropped_area + TLU + eq_value +
           Quality.certified.seeds + Community.seed.banks + Drought.tolerant.varieties + Small.grains +
           Early.planting + Crop.rotation + Intercropping + Cover.crops + Mulching +                                   
           Integrated.pest.management + Compost.and.or.manure + Drip..and.or.micro.irrigation.market +
           Optimum.plant.density + Tree.planting.on.farm + Tree.retention..natural.regeneration..on.farm +
           Improved.livestock.breed +  Improved.animal.shelter + Water.infrastructure + Routine.vaccination +
           Home.vaccination + Castration + Deworming + Dipping + Home.spraying + Paravet + Homemade.animal.feed +                             
           Fodder.production + Fodder.preservation + Survival.feeding + Commercial.feed +                            
           Artificial.insemination + Pen.fattening,
         data = data, family = poisson())

summary(M4)

# write.xlsx(tidy(M4), "Outputs adoption typology//Model dietary diversity - Mbire.xlsx", rowNames = F)




