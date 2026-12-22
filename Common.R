## Rotate function
rot <- function(a) matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2, 2)

## Lookup table
MuvagLookup <- data.frame(
    Name = c("Szántó", "Rét", "Legelő", "Gyümölcsos", "Szőlő", "Kert", "Nádas",
             "Fásított terület", "Erdő", "Halastó", "Kivett"),
    charcode = c("Sz", "R", "L", "Gy", "Sző", "K", "N", "Ft", "E", "Ht", "mk"),
    numcode = c(
        4561, #	Szántó
        4560, #	Rét
        4558, #	Legelő
        4554, #	Gyümölcsös
        4562, #	Szőlő
        4556, #	Kert
        4559, #	Nádas
        4553, #	Fásított terület
        4552, #	Erdő
        4555, #	Halastó
        4557 #	Kivett
    )
)
