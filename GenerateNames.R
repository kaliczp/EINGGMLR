### Source: https://kormany.hu/nyilvantartasok/statisztika/lakossagi-szamadatok
## mkdir Nevek
## Kereszt
## wget https://cdn.kormany.hu/uploads/document/a/ab/abb/abb23fee88bca655a7148ed448b50298bb0e5fa6.xlsx
## Vezeték
## wget https://cdn.kormany.hu/uploads/document/3/32/322/3222d7d872357b8e86e19012582062708af44955.xlsx
library(readxl)
Veznev_df <- as.data.frame(read_excel("Nevek/abb23fee88bca655a7148ed448b50298bb0e5fa6.xlsx")[,-c(1,2)])
names(Veznev_df) <- c("CsaládiNév", "Előfordulás")
sample(Veznev_df$CsaládiNév, 1, replace = TRUE, prob = Veznev_df$Előfordulás)
