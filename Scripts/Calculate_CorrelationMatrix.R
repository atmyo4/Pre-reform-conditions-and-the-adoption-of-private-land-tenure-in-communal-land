library(readxl)
library(dplyr)
library(writexl)
library(ggplot2)
library(tidyr)

# ---------------------------------------------------------------
# Pairwise correlation matrix across every numeric variable in
# MasterDataset.xlsx's DataRaw sheet (mun_code/municipio excluded -
# identifiers, not variables). Pairwise-complete observations, since
# several source variables have NAs for municipios their source
# doesn't cover.
# ---------------------------------------------------------------

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets"

data_raw <- read_excel("~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets/MasterDataset.xlsx", sheet = "DataRaw")

num_vars <- data_raw %>% select(-mun_code, -municipio) %>% select(where(is.numeric))
cat("Variables included (", ncol(num_vars), "):\n", sep = "")
print(names(num_vars))

cor_mat <- cor(num_vars, use = "pairwise.complete.obs")

out_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Analysis/Correlation"

# ---- Excel table ------------------------------------------------
cor_df <- as.data.frame(round(cor_mat, 2)) %>%
  tibble::rownames_to_column("variable")
write_xlsx(list(Correlations = cor_df), path = file.path(out_dir, "CorrelationMatrix_DataRaw.xlsx"))
cat("\nSaved:", file.path(out_dir, "CorrelationMatrix_DataRaw.xlsx"), "\n")

# ---- Heatmap -----------------------------------------------------
plot_df <- cor_mat %>%
  as.data.frame() %>%
  tibble::rownames_to_column("var1") %>%
  pivot_longer(-var1, names_to = "var2", values_to = "r") %>%
  mutate(var1 = factor(var1, levels = colnames(cor_mat)),
         var2 = factor(var2, levels = rev(colnames(cor_mat))))

p <- ggplot(plot_df, aes(var1, var2, fill = r)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                        midpoint = 0, limits = c(-1, 1)) +
  coord_fixed() +
  theme_minimal(base_size = 9) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
        axis.title = element_blank(),
        panel.grid = element_blank()) +
  labs(fill = "r", title = "MasterDataset DataRaw: correlation matrix")

ggsave(file.path(out_dir, "CorrelationMatrix_DataRaw.png"), p,
       width = max(8, 0.35 * ncol(num_vars)), height = max(7, 0.35 * ncol(num_vars)), dpi = 150, limitsize = FALSE)
cat("Saved:", file.path(out_dir, "CorrelationMatrix_DataRaw.png"), "\n")
