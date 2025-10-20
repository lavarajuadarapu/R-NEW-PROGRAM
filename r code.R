library(ggplot2)
library(dplyr)
library(GGally)
library(corrplot)
library(scales)

file_path <- "C:/Users/Lavar/OneDrive/Desktop/R file/employee_performance_dataset.csv"
data <- read.csv(file_path, stringsAsFactors = TRUE)

output_dir <- "C:/Users/Lavar/OneDrive/Desktop/R file/Employee_Visuals"
if (!dir.exists(output_dir)) {
  dir.create(output_dir)
}

numeric_vars <- names(data)[sapply(data, is.numeric)]
cat_vars <- names(data)[sapply(data, is.factor)]


for (var in numeric_vars) {
  p <- ggplot(data, aes_string(x=var)) +
    geom_density(fill="lightgreen", alpha=0.5) +
    labs(title=paste("Distribution Plot of", var), x=var, y="Density")
  
  print(p)
  ggsave(filename=paste0(output_dir, "/", var, "_distribution.png"), plot=p, width=7, height=5)
}

#  Histograms 
for (var in numeric_vars) {
  p <- ggplot(data, aes_string(x=var)) +
    geom_histogram(binwidth=2, fill="skyblue", color="black") +
    labs(title=paste("Histogram of", var), x=var, y="Count")
  
  print(p)
  ggsave(filename=paste0(output_dir, "/", var, "_histogram.png"), plot=p, width=7, height=5)
}

#  Boxplots
for (num_var in numeric_vars) {
  for (cat_var in cat_vars) {
    p <- ggplot(data, aes_string(x=cat_var, y=num_var, fill=cat_var)) +
      geom_boxplot() +
      labs(title=paste("Boxplot of", num_var, "by", cat_var),
           x=cat_var, y=num_var)
    
    print(p)
    ggsave(filename=paste0(output_dir, "/", num_var, "_by_", cat_var, "_boxplot.png"),
           plot=p, width=7, height=5)
  }
}

#  Scatter Plots (numeric pairs) 
if (length(numeric_vars) > 1) {
  combos <- combn(numeric_vars, 2, simplify=FALSE)
  for (pair in combos) {
    p <- ggplot(data, aes_string(x=pair[1], y=pair[2])) +
      geom_point(color="steelblue") +
      geom_smooth(method="lm", se=FALSE, color="red") +
      labs(title=paste("Scatter Plot:", pair[1], "vs", pair[2]),
           x=pair[1], y=pair[2])
    
    print(p)
    ggsave(filename=paste0(output_dir, "/", pair[1], "_vs_", pair[2], "_scatter.png"),
           plot=p, width=7, height=5)
  }
}

#  Heatmap of numeric correlations 
if (length(numeric_vars) > 1) {
  cor_matrix <- cor(data[, numeric_vars], use="complete.obs")
  png(filename=paste0(output_dir, "/correlation_heatmap.png"), width=800, height=600)
  corrplot(cor_matrix, method="color", tl.cex=0.8, main="Correlation Heatmap")
  dev.off()
}

# Bar Charts for categorical variables 
for (cat_var in cat_vars) {
  p <- ggplot(data, aes_string(x=cat_var, fill=cat_var)) +
    geom_bar() +
    labs(title=paste("Bar Chart of", cat_var), x=cat_var, y="Count")
  
  print(p)
  ggsave(filename=paste0(output_dir, "/", cat_var, "_bar_chart.png"), plot=p, width=7, height=5)
}

# Pie Charts for categorical variables
for (cat_var in cat_vars) {
  df <- data %>%
    group_by(!!sym(cat_var)) %>%
    summarise(count=n())
  
  p <- ggplot(df, aes(x="", y=count, fill=!!sym(cat_var))) +
    geom_bar(stat="identity", width=1) +
    coord_polar("y") +
    labs(title=paste("Pie Chart of", cat_var)) +
    theme_void()
  
  print(p)
  ggsave(filename=paste0(output_dir, "/", cat_var, "_pie_chart.png"), plot=p, width=6, height=6)
}

cat("\n✅ All plots generated and saved in folder:", output_dir, "\n")
