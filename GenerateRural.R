library(sf)

students <- read.table("export.csv", sep = ";", head = TRUE)
students$Telep <- 1201

onlyone <- TRUE # No neighbours
megoszt <- TRUE # Double size parcel
doublMinOszt <- FALSE
TrueSubParcel <- FALSE
MeasureLine <- FALSE
source("Common.R")
source("BuildNew.R")
source("BuildFoldkonyv.R")
source("GenerateNames.R")

seedvalue <- 1

## Script generation before execution
header <- "#!/bin/bash\n\n"
cat(header, file = "Convert.sh", append = FALSE)
for(studentnr in 1:nrow(students)){
    set.seed(seedvalue + studentnr)
    studpos <- studentnr + 10
    parcelwidth <- sample(seq(140,200,by=0.1),1)
    parcellength <- sample(seq(350,800,by=0.1),1)
    ## First row of parcels
    p1 <- rbind(c(0,0), c(parcelwidth,0),
                c(parcelwidth,parcellength), c(0,parcellength), c(0,0))
    pol1 <- st_polygon(list(p1))
  if(!onlyone) {
    if(megoszt) {
        pol2 <- pol1 + c(parcelwidth, 0,
                         2 * parcelwidth, 0,
                         2 * parcelwidth, 0,
                         parcelwidth, 0,
                         parcelwidth, 0)
    } else {
        pol2 <- pol1 + rep(c(parcelwidth, 0), 5)
    }
    if(megoszt){
        pol3 <- pol2 +  2 * rep(c(parcelwidth, 0), 5)
    } else {
        pol3 <- pol2 +  rep(c(parcelwidth, 0), 5)
    }
    polmult <- st_sfc(pol1,
                      pol2,
                      pol3 +
                  c(0,0,round(rnorm(1,sd = 0.1),3),0,round(rnorm(1, sd = 0.1),3),0,0,0,0,0))
    polmult.df <- st_sf(data.frame(Selected = c(F,T,F), geom=polmult))
  } else { # !OnlyOne else
        polmult <- st_sfc(pol1)
        polmult.df <- st_sf(data.frame(Selected = TRUE, geom=polmult))
  } # !OnlyOne end
    ## Parcel ID
    hrsz <- sample(60:580,1)
  if(!onlyone) {
    hrsz[2:3] <- hrsz[1] + 1:2
    if(megoszt)
        hrsz[1] <- paste0(hrsz[1], "/2")
  } # OnlyOne end
    polmult.df[, "HRSZ"] <- hrsz
  if(!onlyone) {
    ## Street gen
    streetcoords <- st_coordinates(polmult)
    streetcoords <- unique(streetcoords[streetcoords[,"Y"] < 1,c("X", "Y")])
    endParcel <- streetcoords[nrow(streetcoords), "X"]
    streetLeftRight <- sample(3:50,2)
    streetOtherSide <- sum(c(length(polmult), streetLeftRight))
    streetcoords <- rbind(matrix(rep(0, 2*streetLeftRight[1]), nr = streetLeftRight[1]),
                          streetcoords,
                          matrix(rep(0, 2*streetLeftRight[2]), nr = streetLeftRight[2])
                          )
    ## Left replacement
    streetcoords[1:streetLeftRight[1],"X"] <- seq(-streetLeftRight[1] * parcelwidth,
                                                  -parcelwidth, parcelwidth)
    ## Right replacement
    firstRight <- streetLeftRight[1] + length(polmult) + 2 # plus one side and the next
    streetcoords[firstRight:nrow(streetcoords),"X"] <- seq(endParcel + parcelwidth,
                                                           by = parcelwidth,
                                                           length = nrow(streetcoords) - firstRight + 1)
    streetcoordsOtherSide <- streetcoords[nrow(streetcoords):1,]
    streetcoordsOtherSide[,"Y"] <- sample(seq(-25,-15,by=0.1),1)
    streetcoordsOK <- rbind(streetcoords, streetcoordsOtherSide, streetcoords[1,])
    streetPol <- st_sfc(st_polygon(list(streetcoordsOK)))
    ## Neighboring parcels second row
    neighhrsz <- as.numeric(hrsz[2]) + sample(streetLeftRight[2]:(streetLeftRight[2]+100),1)
    neighhrsz[2:3] <- neighhrsz[1] + 1:2
    if(megoszt)
        neighhrsz[1] <- paste0(neighhrsz[1], "/2")
    nostreetPol.df <- st_sf(data.frame(Selected = F, HRSZ = neighhrsz, geom = polmult + c(0, parcellength)))
    polmultnostreet.df <- rbind(polmult.df, nostreetPol.df)
    ## Add street
    strhrsz <- as.numeric(hrsz[2]) - streetLeftRight[1] - 1
    polmult.df <- rbind(polmultnostreet.df, st_sf(data.frame(Selected = F, HRSZ = strhrsz, geom = streetPol)))
    polmult.df <- cbind(polmult.df, OBJ_FELS = c(rep("BD02", nrow(polmult.df)-1), "BC02"))
    ## FELIRAT field
    polmult.df$FELIRAT <- NA
    kozterLine <- grep("BC", polmult.df[, "OBJ_FELS", drop = TRUE])
    ## In case of measure line
    if(MeasureLine) {
        st_cast(polmult.df, "MULTIPOINT")
    }
  } else { # !OnlyOne else
        polmult.df <- cbind(polmult.df, OBJ_FELS = "BD02")
        polmult.df$FELIRAT <- NA
  } # !OnlyOne end
### Rotate and shift polys
    polmult.df$geometry<-polmult.df$geometry*rot(studpos * pi/40) + c(864000, 100000)
### Text rotation angle
    szovegszog <- studpos*180/40 - 90
    szovegszog <- ifelse(szovegszog < 0, szovegszog + 360, szovegszog)
    polmult.df <- cbind(polmult.df, IRANY = szovegszog)
  if(!onlyone) {
    streetangle <- szovegszog + 90
    streetangle <- ifelse(streetangle > 360, streetangle - 360, streetangle)
    polmult.df[kozterLine, "IRANY"] <- streetangle
  } # !OnlyOne end
## Get rotated, shifted coordinates
    SelectedObjects <- rbind(polmult.df[polmult.df$Selected,], polmult.df[!polmult.df$Selected,])
    point.coords.eov <- round(st_coordinates(SelectedObjects)[, c("X","Y")], 3)
    ## Filter duplicated
    point.coords.eov <- point.coords.eov[!duplicated(point.coords.eov),]
    ReszlPoints <- st_sf(data.frame(Selected = T,
                                    HRSZ=SelectedObjects[1,]$HRSZ,
                                    OBJ_FELS = c("AC02"),
                                    FELIRAT = NA,
                                    IRANY = 0),
                         geometry = st_sfc(st_multipoint(point.coords.eov[1:2,]))
                         )
    ReszlPoints <- rbind(ReszlPoints,
                         st_sf(data.frame(Selected = T,
                                          HRSZ=SelectedObjects[1,]$HRSZ,
                                          OBJ_FELS = c("AC03"),
                                          FELIRAT = NA,
                                          IRANY = 0),
                               geometry = st_sfc(st_multipoint(point.coords.eov[3:nrow(point.coords.eov),]))
                               )
                         )
    polmult.df <- rbind(polmult.df, ReszlPoints)
    ## Additional selected
    Minoszt <- SelectedObjects
    Minoszt$OBJ_FELS <- "BF01"
    if(onlyone) {
        aktmuvel <- sample(MuvagLookup[c(-1,-11), "charcode"], 1)
    } else {
        aktmuvel <- sample(MuvagLookup[1:5, "charcode"], 1)
    }
    defaultMinOszt <- sample(2:6,1)
    if(doublMinOszt) {
        ## Select new MinOszt
        secondMinOszt <- ifelse(defaultMinOszt < 3,
                                defaultMinOszt + 1,
                                defaultMinOszt - 1
                                )
        ## Divide Minoszt polygons
    } else {
        if(aktmuvel %in% c("E", "Ht")) {
            Minoszt$FELIRAT <- aktmuvel
        } else {
            Minoszt$FELIRAT <- paste(aktmuvel, defaultMinOszt)
        }
    }
    if(!onlyone) {
        Minoszt[Minoszt$HRSZ == strhrsz, "FELIRAT"] = "mk"
    }
    ## SubParcel generation
    Alresz <- SelectedObjects
    if(TrueSubParcel) {
        Alresz$OBJ_FELS <- "BE01"
    } else {
        Alresz$OBJ_FELS <- "BETM"
    }
    polmult.df <- rbind(polmult.df, Alresz, Minoszt)
    ## Add CRS
    st_crs(polmult.df) <- 23700
    aktfilename <- paste0("Telkek/",gsub(" ", "", students[studentnr, "Név"]))
### Export gml
    set.seed(seedvalue + studentnr)
    BuildNew(polmult.df, file = paste0(aktfilename, ".gml"), TelepulesId = students[studentnr, "Telep"])
    xml_file <- paste0(aktfilename, ".xml")
    BuildFoldkonyv(polmult.df, file = xml_file)
    pdf_file <- paste0(aktfilename, ".pdf")
    fopcommand <- sprintf("fop -c fop.xconf -xml %s -xsl foldkonyv2pdf.xsl -pdf %s\n", xml_file, pdf_file)
    cat(fopcommand, file = "Convert.sh", append = TRUE)
}
system("chmod +x Convert.sh")
