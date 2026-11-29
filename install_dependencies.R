# Explicit installation only; not run by the analysis runner.
packages <- c("broom","digest","dplyr","ggplot2","gtable","lmtest","patchwork","readr","sandwich","scales","stringr","tidyr")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) install.packages(missing, repos="https://cloud.r-project.org")
