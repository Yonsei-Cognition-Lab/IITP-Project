#-----File path setting-----#
pacman::p_load(rstudioapi)
dirname(rstudioapi::getActiveDocumentContext()$path)
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

#-----Install Packages-----#
rm(list = ls())
set.seed(4228)
pacman::p_load(tidyverse, readr, stringr, dplyr, knitr, BayesFactor, effsize)

#-----Merge participant FT files into one csv-----#

ft_files <- list.files(pattern = "^stVSL_[0-9]+_FT_.*\\.csv$")
ft_files 

dat.list <- list()

for (f in ft_files) {
  
  temp <- read.csv(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
  
  pid  <- str_extract(f, "(?<=stVSL_)[0-9]+(?=_FT)")
  test <- str_extract(f, "(?<=_FT_)[a-z]+(?=_)")
  temp$ID        <- as.integer(pid)
  temp$test_type <- test
  
  dat.list[[f]] <- temp
}

dat.all <- bind_rows(dat.list) %>%
  dplyr::select(ID, test_type, everything())

write.csv(dat.all, "all_dat_FT_Exp3_excl.csv", row.names = FALSE)

kable(head(dat.all))

#-----(1) Preregistered exclusions-----#

# (1-1) Attention-check failure: summed re-presentations across the four checks >= 10
ac_files <- list.files(pattern = "^stVSL_[0-9]+_AC_.*\\.csv$")

dat.ac <- bind_rows(lapply(ac_files, function(f) {
  temp    <- read.csv(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
  temp$ID <- as.integer(str_extract(f, "(?<=stVSL_)[0-9]+(?=_AC)"))
  temp
}))

dat.ac.sum <- dat.ac %>%
  group_by(ID) %>%
  dplyr::summarise(n_checks = n(), n_resets_total = sum(n_resets), .groups = "drop")

kable(dat.ac.sum)

excl.AC <- dat.ac.sum$ID[dat.ac.sum$n_resets_total >= 10]

# (1-2) Response bias: same response key on all 6 trials of any subtest
dat.rb <- dat.all %>%
  group_by(ID, test_type) %>%
  dplyr::summarise(all_same = n_distinct(response) == 1, .groups = "drop")

excl.RB <- unique(dat.rb$ID[dat.rb$all_same])

# participants without an AC file (check)
setdiff(unique(dat.all$ID), dat.ac.sum$ID)

excl.prereg <- sort(union(excl.AC, excl.RB))
cat("\n--- (1) Preregistered exclusions ---\n")
cat("Attention check (sum n_resets >= 10):", excl.AC, "\n")
cat("Response bias (same key on all 6 trials):", excl.RB, "\n")
cat("Total excluded:", length(excl.prereg), "participants ->", excl.prereg, "\n")

dat.all <- dat.all %>% filter(!(ID %in% excl.prereg))

#-----(2) Exclusion: A1 awareness question (q1 == "y")-----#

a1_files <- list.files(pattern = "^stVSL_[0-9]+_A1_.*\\.csv$")

dat.a1 <- bind_rows(lapply(a1_files, function(f) {
  temp    <- read.csv(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM",
                      colClasses = "character")
  temp$ID <- as.integer(str_extract(f, "(?<=stVSL_)[0-9]+(?=_A1)"))
  temp
})) %>%
  dplyr::select(ID, everything()) %>%
  mutate(q1 = tolower(trimws(q1))) %>%
  filter(ID %in% unique(dat.all$ID))

kable(dat.a1)

# participants without A1 file (check)
setdiff(unique(dat.all$ID), dat.a1$ID)

excl.aware <- dat.a1$ID[dat.a1$q1 == "y"]
cat("\n--- (2) Excluded (A1 q1 == y):", length(excl.aware), "participants ---\n")
print(excl.aware)

dat.all <- dat.all %>% filter(!(ID %in% excl.aware))

# remaining N per test
dat.all %>% group_by(test_type) %>% dplyr::summarise(N = n_distinct(ID), .groups = "drop")

#-----Data Preparation-----#

dat.all$test_type   <- factor(dat.all$test_type,
                              levels = c("spatial", "temporal", "indirect"))
dat.all$chosen_cond <- factor(dat.all$chosen_cond)

#-----Proportion Chosen (by participant)-----#

# spatial (true vs foil) -> true
dat.sp <- dat.all %>%
  filter(test_type == "spatial") %>%
  group_by(ID) %>%
  dplyr::summarise(prop_true = mean(chosen_cond == "true"), .groups = "drop")

# temporal (true vs foil) -> true
dat.tp <- dat.all %>%
  filter(test_type == "temporal") %>%
  group_by(ID) %>%
  dplyr::summarise(prop_true = mean(chosen_cond == "true"), .groups = "drop")

# indirect (true vs foil) -> true
dat.ind <- dat.all %>%
  filter(test_type == "indirect") %>%
  group_by(ID) %>%
  dplyr::summarise(prop_true = mean(chosen_cond == "true"), .groups = "drop")

# wide format (Task A: spatial + temporal / Task B: indirect)
dat.prop.A <- dat.sp %>%
  dplyr::rename(spatial = prop_true) %>%
  left_join(dat.tp %>% dplyr::rename(temporal = prop_true), by = "ID")

dat.prop.B <- dat.ind %>%
  dplyr::rename(indirect = prop_true)

kable(dat.prop.A)
kable(dat.prop.B)
write.csv(dat.prop.A, "participant_proportions_FT_Exp3_TaskA_excl.csv", row.names = FALSE)
write.csv(dat.prop.B, "participant_proportions_FT_Exp3_TaskB_excl.csv", row.names = FALSE)

#-----1) Bayesian one-sample t-test-----#

bf.sp  <- ttestBF(x = dat.prop.A$spatial, mu = 0.5)
bf.tp  <- ttestBF(x = dat.prop.A$temporal, mu = 0.5)
bf.ind <- ttestBF(x = dat.prop.B$indirect, mu = 0.5)

# BF for graph
bf.sp.val  <- extractBF(bf.sp)$bf
bf.tp.val  <- extractBF(bf.tp)$bf
bf.ind.val <- extractBF(bf.ind)$bf

cat("\n--- spatial: true vs 0.5 ---\n")
print(bf.sp)
print(t.test(dat.prop.A$spatial, mu = 0.5))

cat("\n--- temporal: true vs 0.5 ---\n")
print(bf.tp)
print(t.test(dat.prop.A$temporal, mu = 0.5))

cat("\n--- indirect: true vs 0.5 ---\n")
print(bf.ind)
print(t.test(dat.prop.B$indirect, mu = 0.5))

#-----2) comparison between spatial vs temporal (Task A, within-subject)-----#

# long format (repeated-measures structure)
dat.prop.A.long <- dat.prop.A %>%
  pivot_longer(cols = c(spatial, temporal),
               names_to = "test_type",
               values_to = "prop") %>%
  mutate(
    ID        = factor(ID),
    test_type = factor(test_type,
                       levels = c("spatial", "temporal"))
  )

kable(head(dat.prop.A.long))

# Bayesian paired t-test (2 levels -> equivalent to RM ANOVA)
bf.sp_tp <- ttestBF(x = dat.prop.A$spatial, y = dat.prop.A$temporal, paired = TRUE)

# BF for graph
bf.sp_tp.val <- extractBF(bf.sp_tp)$bf

cat("\n--- Paired: spatial vs temporal ---\n")
print(bf.sp_tp)
print(t.test(dat.prop.A$spatial, dat.prop.A$temporal, paired = TRUE))

#-----Summary table-----#

summary.tab.A <- dat.prop.A.long %>%
  group_by(test_type) %>%
  dplyr::summarise(
    Mean = mean(prop),
    SD   = sd(prop),
    N    = n(),
    .groups = "drop"
  )
kable(summary.tab.A)

summary.tab.B <- dat.prop.B %>%
  dplyr::mutate(test_type = factor("indirect")) %>%
  group_by(test_type) %>%
  dplyr::summarise(
    Mean = mean(indirect),
    SD   = sd(indirect),
    N    = n(),
    .groups = "drop"
  )
kable(summary.tab.B)

#-----Graph (bar + individual points + 95% CI)-----#

pacman::p_load(ggplot2, Rmisc, ggtext, ggnewscale)

# 95% CI
dat.ci <- group.CI(prop ~ test_type, data = as.data.frame(dat.prop.A.long))
dat.ci <- dat.ci[match(levels(dat.prop.A.long$test_type), dat.ci$test_type), ]

dat.bar <- summary.tab.A
dat.bar$lowerCI <- dat.ci$prop.lower
dat.bar$upperCI <- dat.ci$prop.upper

dat.prop.B.long <- dat.prop.B %>%
  dplyr::rename(prop = indirect) %>%
  mutate(ID = factor(ID), test_type = factor("indirect"))

dat.ci.B <- group.CI(prop ~ test_type, data = as.data.frame(dat.prop.B.long))

dat.bar.B <- summary.tab.B
dat.bar.B$lowerCI <- dat.ci.B$prop.lower
dat.bar.B$upperCI <- dat.ci.B$prop.upper

# Label
label_map <- c(
  "spatial"  = "**Spatial**",
  "temporal" = "**Temporal**",
  "indirect" = "**Indirect**"
)
dat.bar$test_type            <- factor(dat.bar$test_type, levels = names(label_map), labels = label_map)
dat.prop.A.long$test_type2   <- factor(dat.prop.A.long$test_type, levels = names(label_map), labels = label_map)
dat.bar.B$test_type          <- factor(dat.bar.B$test_type, levels = names(label_map), labels = label_map)
dat.prop.B.long$test_type2   <- factor(dat.prop.B.long$test_type, levels = names(label_map), labels = label_map)

bar_colors <- c(
  "**Spatial**"  = "#9FD3E0",  
  "**Temporal**" = "#F5DA8E",  
  "**Indirect**" = "#EDA9AF"   
)
point_colors <- c(
  "**Spatial**"  = "#2A7A8A",
  "**Temporal**" = "#B08900",
  "**Indirect**" = "#800A17"
)

set.seed(4228) 

# Significance label for one-sample t-test
dat.bf <- data.frame(
  test_type = factor(names(label_map), levels = names(label_map), labels = label_map),
  bf        = c(bf.sp.val, bf.tp.val, bf.ind.val)
)
dat.bf$label <- paste0('"BF"[10] == ', sprintf("%.2f", dat.bf$bf))
dat.bf$color <- ifelse(dat.bf$bf >= 1, "red", "black")
dat.bf$y     <- 1.05  

#-----Graph 1) Spatial test-----#

f.sp <-
  ggplot(dat.bar %>% filter(test_type == "**Spatial**"),
         aes(x = test_type, y = Mean, fill = test_type)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey40", linewidth = 0.8) +
  geom_bar(stat = "identity", position = position_dodge(0.8), width = 0.6,
           color = "black", linewidth = 1) +
  geom_jitter(data = dat.prop.A.long %>% filter(test_type == "spatial"),
              aes(x = test_type2, y = prop, color = test_type2),
              position = position_jitter(width = 0.18, height = 0.005, seed = 4228),
              size = 3, alpha = 0.8, shape = 16,
              stroke = 0, inherit.aes = FALSE) +
  scale_color_manual(values = point_colors, guide = "none") +
  geom_errorbar(aes(ymin = lowerCI, ymax = upperCI),
                width = 0, color = "black", linewidth = 0.8) +
  ggnewscale::new_scale_color() +
  geom_text(data = dat.bf %>% filter(test_type == "**Spatial**"),
            aes(x = test_type, y = y, label = label, color = color),
            inherit.aes = FALSE, size = 5, fontface = "bold", parse = TRUE) +
  scale_color_identity() +
  labs(x = NULL, y = "Proportion Chosen") +
  scale_y_continuous(breaks = seq(0, 1, by = 0.25), limits = c(0, NA)) +
  coord_cartesian(ylim = c(0, 1.12), clip = "on") +
  theme_bw(base_size = 24) +
  scale_fill_manual(values = bar_colors, guide = "none") +
  theme(
    text = element_text(size = 24),
    axis.text.x = element_markdown(size = 18, color = "black"),
    axis.text.y = element_text(size = 18, face = "bold", color = "black"),
    axis.title.y = element_text(size = 20, face = "bold", margin = margin(r = 15)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank()
  )

f.sp
ggsave(filename = "Exp3_FTResult_Spatial_excl.png", plot = f.sp, width = 5, height = 8, dpi = 300)

#-----Graph 2) Temporal test-----#

f.tp <-
  ggplot(dat.bar %>% filter(test_type == "**Temporal**"),
         aes(x = test_type, y = Mean, fill = test_type)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey40", linewidth = 0.8) +
  geom_bar(stat = "identity", position = position_dodge(0.8), width = 0.6,
           color = "black", linewidth = 1) +
  geom_jitter(data = dat.prop.A.long %>% filter(test_type == "temporal"),
              aes(x = test_type2, y = prop, color = test_type2),
              position = position_jitter(width = 0.18, height = 0.005, seed = 4228),
              size = 3, alpha = 0.8, shape = 16,
              stroke = 0, inherit.aes = FALSE) +
  scale_color_manual(values = point_colors, guide = "none") +
  geom_errorbar(aes(ymin = lowerCI, ymax = upperCI),
                width = 0, color = "black", linewidth = 0.8) +
  ggnewscale::new_scale_color() +
  geom_text(data = dat.bf %>% filter(test_type == "**Temporal**"),
            aes(x = test_type, y = y, label = label, color = color),
            inherit.aes = FALSE, size = 5, fontface = "bold", parse = TRUE) +
  scale_color_identity() +
  labs(x = NULL, y = "Proportion Chosen") +
  scale_y_continuous(breaks = seq(0, 1, by = 0.25), limits = c(0, NA)) +
  coord_cartesian(ylim = c(0, 1.12), clip = "on") +
  theme_bw(base_size = 24) +
  scale_fill_manual(values = bar_colors, guide = "none") +
  theme(
    text = element_text(size = 24),
    axis.text.x = element_markdown(size = 18, color = "black"),
    axis.text.y = element_text(size = 18, face = "bold", color = "black"),
    axis.title.y = element_text(size = 20, face = "bold", margin = margin(r = 15)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank()
  )

f.tp
ggsave(filename = "Exp3_FTResult_Temporal_excl.png", plot = f.tp, width = 5, height = 8, dpi = 300)

#-----Graph 3) Spatial vs. Temporal-----#

# Significance bracket for paired t-test
bracket_data <- data.frame(
  x1    = 1,
  x2    = 2,
  y     = 1.25,
  label = paste0('"BF"[10] == ', sprintf("%.2f", bf.sp_tp.val)),
  color = ifelse(bf.sp_tp.val >= 1, "red", "black")
)

f.sptp <-
  ggplot(dat.bar, aes(x = test_type, y = Mean, fill = test_type)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey40", linewidth = 0.8) +
  geom_bar(stat = "identity", position = position_dodge(0.8), width = 0.6,
           color = "black", linewidth = 1) +
  geom_jitter(data = dat.prop.A.long, aes(x = test_type2, y = prop, color = test_type2),
              position = position_jitter(width = 0.18, height = 0.005, seed = 4228),
              size = 3, alpha = 0.8, shape = 16,
              stroke = 0, inherit.aes = FALSE) +
  scale_color_manual(values = point_colors, guide = "none") +
  geom_errorbar(aes(ymin = lowerCI, ymax = upperCI),
                width = 0, color = "black", linewidth = 0.8) +
  ggnewscale::new_scale_color() +
  geom_text(data = dat.bf %>% filter(test_type %in% c("**Spatial**", "**Temporal**")),
            aes(x = test_type, y = y, label = label, color = color),
            inherit.aes = FALSE, size = 5, fontface = "bold", parse = TRUE) +
  geom_segment(data = bracket_data, aes(x = x1, xend = x2, y = y, yend = y, color = color),
               inherit.aes = FALSE, linewidth = 0.9) +
  geom_segment(data = bracket_data, aes(x = x1, xend = x1, y = y - 0.02, yend = y, color = color),
               inherit.aes = FALSE, linewidth = 0.9) +
  geom_segment(data = bracket_data, aes(x = x2, xend = x2, y = y - 0.02, yend = y, color = color),
               inherit.aes = FALSE, linewidth = 0.9) +
  geom_text(data = bracket_data, aes(x = (x1 + x2) / 2, y = y + 0.03, label = label, color = color),
            inherit.aes = FALSE, size = 5, fontface = "bold", parse = TRUE) +
  scale_color_identity() +
  labs(x = NULL, y = "Proportion Chosen") +
  scale_y_continuous(breaks = seq(0, 1, by = 0.25), limits = c(0, NA)) +
  coord_cartesian(ylim = c(0, 1.32), clip = "on") +
  theme_bw(base_size = 24) +
  scale_fill_manual(values = bar_colors, guide = "none") +
  theme(
    text = element_text(size = 24),
    axis.text.x = element_markdown(size = 18, color = "black"),
    axis.text.y = element_text(size = 18, face = "bold", color = "black"),
    axis.title.y = element_text(size = 20, face = "bold", margin = margin(r = 15)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank()
  )

f.sptp
ggsave(filename = "Exp3_FTResult_SpatialvsTemporal_excl.png", plot = f.sptp, width = 7, height = 8, dpi = 300)

#-----Graph 4) Indirect test-----#

f.ind <-
  ggplot(dat.bar.B, aes(x = test_type, y = Mean, fill = test_type)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "grey40", linewidth = 0.8) +
  geom_bar(stat = "identity", position = position_dodge(0.8), width = 0.6,
           color = "black", linewidth = 1) +
  geom_jitter(data = dat.prop.B.long, aes(x = test_type2, y = prop, color = test_type2),
              position = position_jitter(width = 0.18, height = 0.005, seed = 4228),
              size = 3, alpha = 0.8, shape = 16,
              stroke = 0, inherit.aes = FALSE) +
  scale_color_manual(values = point_colors, guide = "none") +
  geom_errorbar(aes(ymin = lowerCI, ymax = upperCI),
                width = 0, color = "black", linewidth = 0.8) +
  ggnewscale::new_scale_color() +
  geom_text(data = dat.bf %>% filter(test_type == "**Indirect**"),
            aes(x = test_type, y = y, label = label, color = color),
            inherit.aes = FALSE, size = 5, fontface = "bold", parse = TRUE) +
  scale_color_identity() +
  labs(x = NULL, y = "Proportion Chosen") +
  scale_y_continuous(breaks = seq(0, 1, by = 0.25), limits = c(0, NA)) +
  coord_cartesian(ylim = c(0, 1.12), clip = "on") +
  theme_bw(base_size = 24) +
  scale_fill_manual(values = bar_colors, guide = "none") +
  theme(
    text = element_text(size = 24),
    axis.text.x = element_markdown(size = 18, color = "black"),
    axis.text.y = element_text(size = 18, face = "bold", color = "black"),
    axis.title.y = element_text(size = 20, face = "bold", margin = margin(r = 15)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank()
  )

f.ind
ggsave(filename = "Exp3_FTResult_Indirect_excl.png", plot = f.ind, width = 5, height = 8, dpi = 300)

