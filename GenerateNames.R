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

Kernev_df <- as.data.frame(read_excel("Nevek/3222d7d872357b8e86e19012582062708af44955.xlsx")[,c(2:4,7:9)])
names(Kernev_df) <- c("Ffi", "FfiGyak1", "FfiGyak2", "Női", "NőiGyak1", "NőiGyak2")

generateNames <- function(length = 1, FamilyNames = Veznev_df, GivenNames = Kernev_df, Gender = "M") {
    FamilyUp <- sample(FamilyNames$CsaládiNév, length,
                       replace = TRUE,
                       prob = FamilyNames$Előfordulás)
    if(Gender == "M") {
    GivenUp <- sample(GivenNames$Ffi, length,
                       replace = TRUE,
                       prob = GivenNames$FfiGyak1)
    } else {
        GivenUp <- sample(GivenNames$Női, length,
                          replace = TRUE,
                          prob = GivenNames$NőiGyak1)
    }
    Family <- paste(substring(FamilyUp, 1, 1),
                    tolower(substring(FamilyUp, 2)),
                    sep = "")
    Given <- paste(substring(GivenUp, 1, 1),
                    tolower(substring(GivenUp, 2)),
                    sep = "")
    data.frame(Family, Given)
}
