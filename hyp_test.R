# Testing SES model hypotheses
# Maeve H 11/22/2026
#####################################

# load libraries
library(tidyverse)
library(corrplot)
library(ggpubr)
library(psych)
library(rstatix)
library(patchwork)
library(here)
library(ggrepel)

#########################################

# load table of combined scores

SES_scores <- read.csv(here("data", "SES_scores_FINAL.csv"))


# sum social and ecological scores to create combined score (out of 2)

SES_scores$Soc_score <- SES_scores$gov_score + 
  SES_scores$actors_sco

SES_scores$eco_score <- SES_scores$res_unit_s + 
  SES_scores$res_syst_s

#########################################

# H1: The parcels with the greatest ecological potential for 
### wetland restoration will have the highest social potential 
### for wetland restoration.

# want to use spearman correlation test
# look at scatter plot to test assumptions

ggplot(data = SES_scores,
       aes(x = Soc_score, y = eco_score)) + 
  geom_point(color = "black", size = 3) + 
  labs(title = "Social scores vs. Ecological scores",
       x = "Social scores",
       y = "Ecological scores") + 
  theme_minimal()

# not clearly linear, also not clearly monotonic... we shall see

soc_ecol_corr <- cor.test(x = SES_scores$Soc_score, 
                           y = SES_scores$eco_score, 
                           method = "spearman")
soc_ecol_corr

# interpretation: 
### rho being positive but small indicates a positive monotonic relationship, but a weak one
### p < 0.05, indicating that the two variables are correlated (reject null that the relationship is not monotonic)

# validate with pearson
soc_ecol_corr_pear <- cor.test(SES_scores$Soc_score, SES_scores$eco_score, method = "pearson")
soc_ecol_corr_pear
# p > 0.05, fail to reject null 

# visualize
spear_corr_vis <- ggplot(SES_scores, aes(Soc_score, eco_score)) +
  geom_point(size = 2, alpha = 0.7) +
  stat_cor(method = "spearman") +
  labs(x = "Social score", y = "Ecological score") +
  theme_minimal()
spear_corr_vis

ggsave(here("figures", "ecol_soc_corr_spear.jpg"), spear_corr_vis,
       width = 7, height = 7, dpi = 500, bg = "white")

### now, want to test whether the  top ecological parcels have the highest social potential

# define top tier of ecological scores
SES_scores <- SES_scores |> 
  mutate(eco_tier = ntile(eco_score, 4),
         eco_top  = ifelse(eco_tier == 4, "Top quartile", "Rest"))

# compare the social potential between top quartile and the rest using a wilcox test
wilcox_test(SES_scores, Soc_score ~ eco_top)
# p = 0.336, fail to reject null, no evidence that the top scores differ
wilcox_effsize(SES_scores, Soc_score ~ eco_top)
# small effect size

# Across all quartiles
kruskal_test(SES_scores, Soc_score ~ eco_top)
dunn_test(SES_scores, Soc_score ~ eco_top, p.adjust.method = "bonferroni")

# visualize 
ecol_soc_quant_comp <- ggplot(SES_scores, aes(factor(eco_tier), Soc_score)) +
  geom_boxplot(fill = "lightgreen") +
  geom_jitter(width = 0.15, alpha = 0.5) +
  labs(x = "Ecological score quartile", y = "Social score") +
  theme_minimal()
ecol_soc_quant_comp

ggsave(here("figures", "ecol_soc_quantile_boxplot.jpg"), ecol_soc_quant_comp,
       width = 5, height = 7, units = "in", dpi = 300)

# Overlap of top-ranked parcels (e.g., top 10)
top_eco    <- SES_scores %>% slice_max(eco_score, n = 10) %>% pull(TMK)
top_social <- SES_scores %>% slice_max(Soc_score, n = 10) %>% pull(TMK)
intersect(top_eco, top_social)
length(intersect(top_eco, top_social))
### only two parcels rank in the top ten of both: 248002045 and 248002007

# update the scatterplot of social and ecological scores to label these two points
top3_points <- SES_scores %>%
  filter(TMK %in% c(248002045, 248002007))

# plot with two points labeled
spear_cor_vis_update <- ggplot(SES_scores, aes(Soc_score, eco_score)) +
  geom_point(size = 2, alpha = 0.7) +
  # Highlight the two selected points
  geom_point(data = top3_points, size = 2.5, color = "red") +
  geom_text_repel(
    data = top3_points,
    aes(label = TMK),
    size = 3.5,
    box.padding = 0.35
  ) +
  stat_cor(method = "spearman") +
  labs(x = "Social score", y = "Ecological score") +
  theme_minimal()
spear_cor_vis_update

ggsave(here("figures", "updated_scatterplot.jpg"), spear_cor_vis_update,
       width = 6, height = 5, units = "in", dpi = 300)

# weak association indicates a mismatch between where restoration is ecol best and soc feasible
# overall, monotonic relationship but no evidence that the top ecol are the top soc = reject H1

#################################################
# H2: correlation between the social components and the ecological components

# Social: Actors vs. Governance
cor.test(SES_scores$actors_sco, SES_scores$gov_score, method = "spearman")

# Ecological: Resource Units vs. Resource System
cor.test(SES_scores$res_unit_s, SES_scores$res_syst_s, method = "spearman")

# make nice correlation matrix for report/presentation

# Variables in order
vars <- c("res_syst_s", "res_unit_s", "actors_sco", "gov_score")

# Nice labels (same order as vars)
nice_labels <- c("Resource\nSystem", "Resource\nUnits", "Actors", "Governance\nSystem")

# Full correlation matrix with significance
# holm adjustment controls probability of making any false postitives
cor_res <- corr.test(SES_scores[, vars], method = "spearman", adjust = "holm")
r_mat <- cor_res$r   # coefficients
p_mat <- cor_res$p  # adjusted p-values

# rename rows and columns of coeff and p-val matrices
rownames(r_mat) <- colnames(r_mat) <- nice_labels
rownames(p_mat) <- colnames(p_mat) <- nice_labels

# plot correlation matrix
corr_matrix <- corrplot(r_mat,
                        p.mat = p_mat, # define matrices
                        method = "color", # make it look nice
                        type = "upper",
                        addCoef.col = "black", # label coeff
                        number.cex = 1.1, # define size of corr coeff text
                        sig.level = 0.05, # set alpha
                        insig = "blank", # make insignificant relationships blank
                        tl.col = "black", # make text black
                        tl.cex = 1.1, # text size
                        tl.srt = 45, # label angle
                        cl.cex = 0.9,  # colorbar text size
                        col = colorRampPalette(c("goldenrod", "white", "seagreen"))(200),
                        diag = TRUE,
                        mar = c(0, 0, 1, 0))
corr_matrix
# saved image through pop-up + ctrl S

# results: within-domain correlations are positive and moderate (rho = 0.4 and rho = 0.33)
# but... the cross-domain correlations are also positive and similar magnitude, moderately interrelated

###################################################
# H3: spatial variation

# is there variation?
vars <- c("gov_score", "actors_sco", "res_unit_s", "res_syst_s",
          "eco_score", "Soc_score")
# first, establish what "substantial variation" means based on possible range
# Possible range for each variable
scale_info <- tibble(
  variable = vars,
  scale_min = c(0, 0, 0, 0, 0, 0),
  scale_max = c(1, 1, 1, 1, 2, 2)
) %>%
  mutate(scale_range = scale_max - scale_min)

# variation is substantial if the observed range 
## covers at least 50% of the possible scale and the IQR covers at least 20%

variation_summary <- SES_scores %>%
  select(all_of(scale_info$variable)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  group_by(variable) %>%
  summarise(mean = mean(value, na.rm = TRUE),
            sd   = sd(value, na.rm = TRUE),
            iqr  = IQR(value, na.rm = TRUE),
            obs_min = min(value, na.rm = TRUE),
            obs_max = max(value, na.rm = TRUE),
            obs_range = obs_max - obs_min) %>%
  left_join(scale_info, by = "variable") %>%
  mutate(range_pct = 100 * obs_range / scale_range,   # share of full scale actually used
         iqr_pct   = 100 * iqr / scale_range,         # spread of the middle 50% of parcels
         sd_pct    = 100 * sd / scale_range)

variation_summary %>% select(variable, obs_range, range_pct, iqr_pct, sd_pct)
# result: the values span at least 50% of the possible range, but the IQR is less than 20% for all but 1
# this indicates that there is not substantial variation of scores :(
# but range pct still signif, indicating mostly similar parcels with some outliers

plot_data <- variation_summary %>%
  mutate(label = recode(variable,
                        gov_score = "Governance\nSystems",
                        actors_sco = "Actors",
                        res_unit_s = "Resource\nUnits",
                        res_syst_s = "Resource\nSystem",
                        eco_score = "Ecological\n(combined)",
                        Soc_score = "Social\n(combined)"),
         label = factor(label, levels = label),
         group = ifelse(variable %in% c("eco_score", "Soc_score"),
                        "Combined", "Dimension"))

IQR_barplot <- ggplot(plot_data, aes(label, iqr_pct, fill = group)) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = 20, linetype = "dashed", color = "firebrick", linewidth = 0.8) +
  annotate("text", x = Inf, y = 20, label = "20% threshold",
           hjust = 1.1, vjust = -0.6, color = "firebrick", size = 3.5) +
  scale_fill_manual(values = c("Dimension" = "#5B8DB8", "Combined" = "#2F5D50")) +
  labs(x = NULL, y = "IQR as % of possible scale", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.x = element_blank())
IQR_barplot

ggsave(here("figures", "IQR_barplot.jpg"), IQR_barplot, 
       width = 8, height = 6, units = "in", dpi = 300)
# is it spatially structured?
## use Arc to answer!