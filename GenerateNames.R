### Source: https://kormany.hu/nyilvantartasok/statisztika/lakossagi-szamadatok
## mkdir Nevek
## Kereszt
## wget https://cdn.kormany.hu/uploads/document/a/ab/abb/abb23fee88bca655a7148ed448b50298bb0e5fa6.xlsx
## Vezeték
## wget https://cdn.kormany.hu/uploads/document/3/32/322/3222d7d872357b8e86e19012582062708af44955.xlsx
library(readxl)
## Import Family names
Veznev_df <- as.data.frame(read_excel("Nevek/abb23fee88bca655a7148ed448b50298bb0e5fa6.xlsx")[,-c(1,2)])
names(Veznev_df) <- c("CsaládiNév", "Előfordulás")

generateNames <- function(length = 1, FamilyNames = Veznev_df) {
    FamilyUp <- sample(FamilyNames$CsaládiNév, length,
                       replace = TRUE,
                       prob = FamilyNames$Előfordulás)
    Family <- paste(substring(FamilyUp, 1, 1),
                    tolower(substring(FamilyUp, 2)),
                    sep = "")
    data.frame(Family)
}
