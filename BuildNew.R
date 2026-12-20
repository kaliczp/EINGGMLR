BuildNew <- function(fulldf, file = NULL, adminarea = NULL, TelepulesId = 3400) {
    require(XML)
    require(sf)
    require(lwgeom)
    ## To prevent scientific notation
    options(scipen=999)
    ## Lookup table
    MuvagLookup <- data.frame(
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
    ## Get DAT code and class
    DATcode <- as.vector(fulldf[, "OBJ_FELS", drop = TRUE])
    DATclass <- substr(DATcode, start = 1, stop = 1 )
    ## Building?
    if(any(DATclass == "C")) {
        epuletpoly <- fulldf[DATclass == "C",]
        ParcelPoly <- fulldf[!DATclass == "C",]
        modDATclass <- DATclass[!DATclass == "C"]
    } else {
        modDATclass <- DATclass
        ParcelPoly <- fulldf
    }
    ## Text?
    if(any(DATclass == "T")) {
        texts <- fulldf[DATclass == "T",]
        ParcelPoly <- ParcelPoly[!modDATclass == "T",]
        modDATclass <- modDATclass[!modDATclass == "T"]
    }
    ## Points?
    if(any(DATclass == "A")) {
        points <- fulldf[DATclass == "A",]
        ParcelPoly <- ParcelPoly[!modDATclass == "A",]
        modDATclass <- modDATclass[!modDATclass == "A"]
    } else {
        error("No points (AC DAT class)included")
    }
    ## Nonresid?
    if(any(DATcode %in% c("BETM", "BE01", "BF01"))) {
        ## BETM can be appeare even paralell with BE01
        if(any(DATcode == "BETM")) {
        NonresidPolyAlr <- fulldf[DATcode == "BETM",]
        ParcelPoly <- ParcelPoly[!ParcelPoly$OBJ_FELS == "BETM",]
        }
        if(any(DATcode == "BE01")) {
            if(any(ls() == "NonresidPolyAlr")) {
                NonresidPolyAlr <- rbind(NonresidPolyAlr, fulldf[DATcode == "BE01",])
            } else {
                NonresidPolyAlr <- fulldf[DATcode == "BE01",]
            }
        }
        ParcelPoly <- ParcelPoly[!ParcelPoly$OBJ_FELS == "BE01",]
        NonresidPolyMino <- fulldf[DATcode == "BF01",]
        ParcelPoly <- ParcelPoly[!ParcelPoly$OBJ_FELS == "BF01",]
    }
    if(any(modDATclass != "B")) {
        warning("Unprocessed class in input!")
    }
    ## Selected poly
    currParcelPoly <- which(ParcelPoly$Selected)
    ## Külterület, belterület?
    ParcelDATClass <- ParcelPoly[currParcelPoly, "OBJ_FELS", drop = TRUE][1]
    Fekves <- ifelse(ParcelDATClass == "BD01" | ParcelDATClass == "BC01", 3719, 3720) # Bel, kul
    ## CRS
    srsName <- paste0("urn:x-ogc:def:crs:",st_crs(ParcelPoly)$input)
    ## Number of polys
    nrpoly <- nrow(ParcelPoly)
    ## Generate fids more to prevent duplication
    allfid <- round(abs(rnorm(1))*10^14) +
        round(abs(rnorm(nrpoly+3, sd = 0.01)*10^4))
    ## Drop possible duplication and cut to numbers
    allfid <- unique(allfid)[1:nrpoly]
    currfid <- allfid[currParcelPoly]
    doc <- newXMLDoc()
    ## Meta data creation
    ns <- c(eing = "eing.foldhivatal.hu",
            gml = "http://www.opengis.net/gml",
            xlink = "http://www.w3.org/1999/xlink",
            xs="http://www.w3.org/2001/XMLSchema")
    newgml <- newXMLNode("FeatureCollection", namespaceDefinitions = ns,
                         namespace = "gml", doc = doc)
    ## Create MetaData chidren
    metaprop <-  newXMLNode("metaDataProperty", parent = newgml, namespace = "gml")
    genericmeta <-  newXMLNode("GenericMetaData", parent = metaprop, namespace = "gml")
    metalist <-  newXMLNode("MetaDataList", parent = genericmeta)
    ## Generate last portion of gmlID
    EndOfgmlID <- paste0(sample(c(1:10, "a", "b", "c", "d", "e", "f"),12), collapse = "")
    newXMLNode("gmlID", paste0("691da01c-7911-45a7-b831-", EndOfgmlID), parent = metalist)
    newXMLNode("gmlExportDate", round(as.numeric(Sys.time())), parent = metalist)
    ## Test more selected
    if(length(currfid) > 1) {
        currfidtext <- paste(currfid, collapse = " ")
    } else {
        currfidtext <- currfid
    }
    newXMLNode("gmlGeobjIds", currfidtext, parent = metalist)
    newXMLNode("xsdVersion", "2.8", parent = metalist)
### Data processing
    ## First create featrue Members node
    metadataNode <- newXMLNode("featureMembers", parent = newgml, namespace = "gml")
    ## Only two cases OK; 1 or more than 3
    if(nrpoly > 2) {
        ## Selected poly last in the order because point generation
        if(length(currParcelPoly > 1)) { # Ordering parcels
            ## Maybe better order it with the current indicator. It works with TRUE, FALSE.
            orderedParcelPoly <- c(1:(currParcelPoly[1]-1),
            (currParcelPoly[length(currParcelPoly)]+1):nrpoly,
            currParcelPoly)
        } else {
        orderedParcelPoly <- c(1:(currParcelPoly-1), (currParcelPoly+1):nrpoly, currParcelPoly)
        }
    } else {
        orderedParcelPoly <- currParcelPoly
    }
    for(actualParcelPoly in orderedParcelPoly) {
        ## Coordinates prepcocessing
        coords.matrix <- round(st_coordinates(ParcelPoly[actualParcelPoly,])[, c("X","Y")], 3)
        ## Revers order compared OGC/GML CCW
        if(!st_is_polygon_cw(ParcelPoly[actualParcelPoly,])) {
            coords.matrix <- coords.matrix[nrow(coords.matrix):1,]
        }
        coords <- as.numeric(t(coords.matrix))
        ## Remove duplicated points
        coords.matrix <- coords.matrix[!duplicated(coords.matrix),]
        ## Poly area calcualtion
        if(is.null(adminarea)) {
            ## Without error
            adminareagen <- round(st_area(ParcelPoly[actualParcelPoly,]))
        }
### Create features
        ## Create a parcel node
        parcelNode = newXMLNode("FOLDRESZLETEK", parent=metadataNode, namespace = "eing")
        addAttributes(parcelNode, "gml:id" = paste0("fid-", allfid[actualParcelPoly]))
        parcelBounded <- newXMLNode("boundedBy", parent=parcelNode, namespace = "gml")
        parcelEnvelope <- newXMLNode("Envelope", parent=parcelBounded, namespace = "gml")
        addAttributes(parcelEnvelope, srsDimension = 2, srsName = srsName)
        addChildren(parcelEnvelope, newXMLNode("lowerCorner", paste(min(coords.matrix[,1]), min(coords.matrix[,2])), namespace = "gml"))
        addChildren(parcelEnvelope, newXMLNode("upperCorner", paste(max(coords.matrix[,1]), max(coords.matrix[,2])), namespace = "gml"))
        addChildren(parcelNode, newXMLNode("GEOBJ_ID", allfid[actualParcelPoly], namespace = "eing"))
        actDATcode <- as.character(ParcelPoly[actualParcelPoly,"OBJ_FELS", drop = TRUE])
        addChildren(parcelNode, newXMLNode("OBJ_FELS", actDATcode, namespace = "eing"))
        addChildren(parcelNode, newXMLNode("RETEG_ID", 20, namespace = "eing"))
        addChildren(parcelNode, newXMLNode("RETEG_NEV", "Földrészletek" , namespace = "eing"))
        addChildren(parcelNode, newXMLNode("JOGI_STATUSZ", namespace = "eing"))
        addChildren(parcelNode, newXMLNode("MODOSITAS_DATUM", namespace = "eing"))
        addChildren(parcelNode, newXMLNode("TELEPULES_ID", TelepulesId, namespace = "eing"))
        addChildren(parcelNode, newXMLNode("FEKVES", Fekves, namespace = "eing"))
        if(actDATcode %in% c("BC01", "BC02")) {
            streethrsz <- st_drop_geometry(ParcelPoly[actualParcelPoly, "HRSZ", drop = TRUE])
            addChildren(parcelNode, newXMLNode("HRSZ", streethrsz, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FELIRAT", paste0(
                                                              "(",
                                                              ifelse(Fekves == 3719, "", "0"),
                                                              streethrsz,
                                                              ")"),
                                               namespace = "eing"))
            parcelhrsz <- streethrsz # for rural processing
        } else {
            parcelhrsz <- st_drop_geometry(ParcelPoly[actualParcelPoly, "HRSZ", drop = TRUE])
            addChildren(parcelNode, newXMLNode("HRSZ", parcelhrsz, namespace = "eing"))
            parcelhrszfelirat <- ifelse(Fekves == 3719, parcelhrsz, paste0("0",parcelhrsz))
            addChildren(parcelNode, newXMLNode("FELIRAT", parcelhrszfelirat, namespace = "eing"))
        }
        addChildren(parcelNode, newXMLNode("SZINT", 0, namespace = "eing"))
        ## Text angle
        textangle <- as.character(ParcelPoly[actualParcelPoly,"IRANY", drop = TRUE])
        addChildren(parcelNode, newXMLNode("IRANY", textangle, namespace = "eing"))
        if(Fekves[1] == 3720) { # In case of rural
            addChildren(parcelNode, newXMLNode("MUVEL_AG", namespace = "eing")) # Info in TERMF
        } else { # In case of residential
            addChildren(parcelNode, newXMLNode("MUVEL_AG", 4557, namespace = "eing")) # Kivett
        }
        addChildren(parcelNode, newXMLNode("JOGI_TERULET", adminareagen, namespace = "eing"))
        parcelGeometry <- newXMLNode("geometry", parent=parcelNode, namespace = "eing")
        parcelPolygon <- newXMLNode("Polygon", parent=parcelGeometry, namespace = "gml")
        addAttributes(parcelPolygon, srsDimension = 2, srsName = srsName)
        parcelExterior <- newXMLNode("exterior", parent=parcelPolygon, namespace = "gml")
        parcelRing <- newXMLNode("LinearRing", parent=parcelExterior, namespace = "gml")
        addAttributes(parcelRing, srsDimension = 2)
        addChildren(parcelRing, newXMLNode("posList", paste(coords, collapse = " "), namespace = "gml"))
        foldrID <- allfid[actualParcelPoly] # Collect all actual parcelID
### Create alrészlet in the case of rural parcels.
    if(Fekves[1] == 3720) {
        ## fid extension
        extrafid <- allfid[actualParcelPoly] + round(abs(rnorm(1, sd = 0.01)*10^5))
            alrID <- extrafid # Collect all in one object
#### Quality class
            QualityClassPoly <- NonresidPolyMino[NonresidPolyMino$HRSZ == parcelhrsz,]
            extrafid <- extrafid + round(abs(rnorm(1, sd = 0.01)*10^2)) + 1
            ## Create a new quality class
            parcelNode = newXMLNode("TERMOFOLD_MINOSEGI_OSZTALYOK", parent=metadataNode, namespace = "eing")
            addAttributes(parcelNode, "gml:id" = paste0("fid-", extrafid))
            parcelBounded <- newXMLNode("boundedBy", parent=parcelNode, namespace = "gml")
            parcelEnvelope <- newXMLNode("Envelope", parent=parcelBounded, namespace = "gml")
            addAttributes(parcelEnvelope, srsDimension = 2, srsName = srsName)
            addChildren(parcelEnvelope, newXMLNode("lowerCorner", paste(min(coords.matrix[,1]), min(coords.matrix[,2])), namespace = "gml"))
            addChildren(parcelEnvelope, newXMLNode("upperCorner", paste(max(coords.matrix[,1]), max(coords.matrix[,2])), namespace = "gml"))
            addChildren(parcelNode, newXMLNode("GEOBJ_ID", extrafid, namespace = "eing"))
            actDATcode <- as.character(QualityClassPoly[,"OBJ_FELS", drop = TRUE])
            addChildren(parcelNode, newXMLNode("OBJ_FELS", actDATcode, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("RETEG_ID", 23, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("RETEG_NEV", "Termőföld-minőségi osztályok" , namespace = "eing"))
            addChildren(parcelNode, newXMLNode("JOGI_STATUSZ", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("MODOSITAS_DATUM", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("TELEPULES_ID", TelepulesId, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FEKVES", Fekves, namespace = "eing"))
            parcelhrsz <- st_drop_geometry(QualityClassPoly[QualityClassPoly, "HRSZ", drop = TRUE])
            addChildren(parcelNode, newXMLNode("HRSZ", parcelhrsz, namespace = "eing"))
            ## MUVEL_AG and FELIRAT PROCESSING
            ## Select code
            QualText <- st_drop_geometry(QualityClassPoly[QualityClassPoly, "FELIRAT", drop = TRUE])
            if(QualText == "mk" | QualText == "Ht" | QualText == "E") {
                muvagCharOnly <- QualText
                QualClassNr <- 7545
            } else {
                muvagChar <- unlist(strsplit(QualText, split = " "))
                QualClassNr <- 1000001500 + as.numeric(muvagChar[2])
                muvagCharOnly <- muvagChar[1]
            }
            ## Search with match() from lookup table above
            muvagIndex <- match(muvagCharOnly, MuvagLookup$charcode)
            muvagKodID <- MuvagLookup[muvagIndex, "numcode"]
            addChildren(parcelNode, newXMLNode("FELIRAT", QualText, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("SZINT", 0, namespace = "eing"))
            ## Text angle
            textangle <- as.character(ParcelPoly[actualParcelPoly,"IRANY", drop = TRUE])
            addChildren(parcelNode, newXMLNode("IRANY", textangle, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("MUVEL_AG", muvagKodID, namespace = "eing")) # Nem ism
            addChildren(parcelNode, newXMLNode("JOGI_TERULET", adminareagen, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("MIN_OSZT", QualClassNr, namespace = "eing")) # Nem ism
            addChildren(parcelNode, newXMLNode("ALR_ID", alrID[1], namespace = "eing")) # Nem ism
            addChildren(parcelNode, newXMLNode("FRSZ_ID", foldrID[1], namespace = "eing")) # Nem ism
            parcelGeometry <- newXMLNode("geometry", parent=parcelNode, namespace = "eing")
            parcelPolygon <- newXMLNode("Polygon", parent=parcelGeometry, namespace = "gml")
            addAttributes(parcelPolygon, srsDimension = 2, srsName = srsName)
            parcelExterior <- newXMLNode("exterior", parent=parcelPolygon, namespace = "gml")
            parcelRing <- newXMLNode("LinearRing", parent=parcelExterior, namespace = "gml")
            addAttributes(parcelRing, srsDimension = 2)
            addChildren(parcelRing, newXMLNode("posList", paste(coords, collapse = " "), namespace = "gml"))
### Alreszl sub-parcel creation
            AlreszPoly <- NonresidPolyAlr[NonresidPolyAlr$HRSZ == parcelhrsz,]
            ## Create a new alreszl
            parcelNode = newXMLNode("ALRESZLETEK", parent=metadataNode, namespace = "eing")
            addAttributes(parcelNode, "gml:id" = paste0("fid-", alrID))
            parcelBounded <- newXMLNode("boundedBy", parent=parcelNode, namespace = "gml")
            parcelEnvelope <- newXMLNode("Envelope", parent=parcelBounded, namespace = "gml")
            addAttributes(parcelEnvelope, srsDimension = 2, srsName = srsName)
            addChildren(parcelEnvelope, newXMLNode("lowerCorner",paste(min(coords.matrix[,1]), min(coords.matrix[,2])), namespace = "gml"))
            addChildren(parcelEnvelope, newXMLNode("upperCorner", paste(max(coords.matrix[,1]), max(coords.matrix[,2])), namespace = "gml"))
            addChildren(parcelNode, newXMLNode("GEOBJ_ID", alrID, namespace = "eing"))
            actDATcode <- as.character(AlreszPoly[,"OBJ_FELS", drop = TRUE])
            addChildren(parcelNode, newXMLNode("OBJ_FELS", actDATcode, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("RETEG_ID", 21, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("RETEG_NEV", "Alrészletek" , namespace = "eing"))
            addChildren(parcelNode, newXMLNode("JOGI_STATUSZ", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("MODOSITAS_DATUM", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("TELEPULES_ID", TelepulesId, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FEKVES", Fekves, namespace = "eing"))
            parcelhrsz <- st_drop_geometry(AlreszPoly[AlreszPoly, "HRSZ", drop = TRUE])
            addChildren(parcelNode, newXMLNode("HRSZ", parcelhrsz, namespace = "eing"))
            parcelhrszfelirat <- ifelse(Fekves == 3719, parcelhrsz, paste0("0",parcelhrsz))
            addChildren(parcelNode, newXMLNode("ALATORES", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FELIRAT", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("SZINT", 0, namespace = "eing"))
            ## Text angle
            textangle <- as.character(ParcelPoly[actualParcelPoly,"IRANY", drop = TRUE])
            addChildren(parcelNode, newXMLNode("IRANY", textangle, namespace = "eing"))
            alrMuvag <- ifelse(actDATcode == "BETM", 1000001970, muvagKodID)
            addChildren(parcelNode, newXMLNode("MUVEL_AG", alrMuvag, namespace = "eing")) # Nem ism
            addChildren(parcelNode, newXMLNode("JOGI_TERULET", adminareagen, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FRSZ_ID", foldrID[1], namespace = "eing")) # Nem ism
            parcelGeometry <- newXMLNode("geometry", parent=parcelNode, namespace = "eing")
            parcelPolygon <- newXMLNode("Polygon", parent=parcelGeometry, namespace = "gml")
            addAttributes(parcelPolygon, srsDimension = 2, srsName = srsName)
            parcelExterior <- newXMLNode("exterior", parent=parcelPolygon, namespace = "gml")
            parcelRing <- newXMLNode("LinearRing", parent=parcelExterior, namespace = "gml")
            addAttributes(parcelRing, srsDimension = 2)
            addChildren(parcelRing, newXMLNode("posList", paste(coords, collapse = " "), namespace = "gml"))
        } # End of rural ALR, MIN
    } # for foldr

### Building
    if(any(DATclass == "C")) {
        buildnum <- nrow(epuletpoly)
        buildfid <- currfid[1] + round(abs(rnorm(1))*10) + 1:buildnum
        for(actbuildingpoly in 1:buildnum) {
            ## Coordinates prepcocessing
            buildcoords.matrix <- round(st_coordinates(epuletpoly[actbuildingpoly,])[, c("X","Y")], 3)
            ## Revers order compared OGC/GML CCW
            if(!st_is_polygon_cw(epuletpoly[actbuildingpoly,])) {
                buildcoords.matrix <- buildcoords.matrix[nrow(buildcoords.matrix):1,]
            }
            buildcoords <- as.numeric(t(buildcoords.matrix))
            ## Remove duplicated points
            buildcoords.matrix <- buildcoords.matrix[!duplicated(buildcoords.matrix),]
            ## Poly area calcualtion
            if(is.null(adminarea)) {
                ## Without error
                adminareagen <- round(st_area(epuletpoly[actbuildingpoly,]))
            }
            ## Create a parcel node
            parcelNode = newXMLNode("EPULETEK", parent=metadataNode, namespace = "eing")
            addAttributes(parcelNode, "gml:id" = paste0("fid-", buildfid[actbuildingpoly]))
            parcelBounded <- newXMLNode("boundedBy", parent=parcelNode, namespace = "gml")
            parcelEnvelope <- newXMLNode("Envelope", parent=parcelBounded, namespace = "gml")
            addAttributes(parcelEnvelope, srsDimension = 2, srsName = srsName)
            addChildren(parcelEnvelope, newXMLNode("lowerCorner",
                                                   paste(min(buildcoords.matrix[,1]),
                                                         min(buildcoords.matrix[,2])),
                                                   namespace = "gml"))
            addChildren(parcelEnvelope, newXMLNode("upperCorner",
                                                   paste(max(buildcoords.matrix[,1]),
                                                         max(buildcoords.matrix[,2])),
                                                   namespace = "gml"))
            addChildren(parcelNode, newXMLNode("GEOBJ_ID", buildfid[actbuildingpoly],
                                               namespace = "eing"))
            actDATcode <- as.character(epuletpoly[actbuildingpoly,"OBJ_FELS", drop = TRUE])
            addChildren(parcelNode, newXMLNode("OBJ_FELS", actDATcode, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("RETEG_ID", 8, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("RETEG_NEV", "Épület" , namespace = "eing"))
            addChildren(parcelNode, newXMLNode("JOGI_STATUSZ", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("MODOSITAS_DATUM", namespace = "eing"))
            addChildren(parcelNode, newXMLNode("TELEPULES_ID", TelepulesId, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FEKVES", Fekves, namespace = "eing")) # Belter
            buildhrsz <- st_drop_geometry(epuletpoly[actbuildingpoly, "HRSZ", drop = TRUE])
            addChildren(parcelNode, newXMLNode("HRSZ", buildhrsz, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FELIRAT", paste0(actbuildingpoly,".ép"),
                                               namespace = "eing"))
            addChildren(parcelNode, newXMLNode("SZINT", 0, namespace = "eing"))
            ## Text angle
            textangle <- as.character(epuletpoly[actbuildingpoly,"IRANY", drop = TRUE])
            addChildren(parcelNode, newXMLNode("IRANY", textangle, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("SORSZAM", actbuildingpoly, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("JOGI_TERULET", adminareagen, namespace = "eing"))
            addChildren(parcelNode, newXMLNode("FRSZ_ID", allfid[currParcelPoly[1]], namespace = "eing"))
            parcelGeometry <- newXMLNode("geometry", parent=parcelNode, namespace = "eing")
            parcelPolygon <- newXMLNode("Polygon", parent=parcelGeometry, namespace = "gml")
            addAttributes(parcelPolygon, srsDimension = 2, srsName = srsName)
            parcelExterior <- newXMLNode("exterior", parent=parcelPolygon, namespace = "gml")
            parcelRing <- newXMLNode("LinearRing", parent=parcelExterior, namespace = "gml")
            addAttributes(parcelRing, srsDimension = 2)
            addChildren(parcelRing, newXMLNode("posList", paste(buildcoords, collapse = " "), namespace = "gml"))
            ## Add buildcoords.matrix coords.matrix
            coords.matrix <- rbind(coords.matrix, buildcoords.matrix)
        }
    }
### Points
    ## Random point geneeration related to original
    currfidother <- currfid[1] + round(abs(rnorm(1))*10^6)
    ## Address coordinate if residential area non-public
    if(DATcode[currParcelPoly[1]] == "BD01") { # Work with more address cordinates!
        suppressWarnings( # Prevent known warning about attributes
            currcentroid <- st_centroid(ParcelPoly[currParcelPoly[1],])
        )
        addresscoordpoint <- round(st_coordinates(currcentroid))
        pointNode <- newXMLNode("CIMKOORDINATA", parent=metadataNode, namespace = "eing")
        addAttributes(pointNode, "gml:id" = paste0("fid-", currfidother))
        pointBounded <- newXMLNode("boundedBy", parent=pointNode, namespace = "gml")
        pointEnvelope <- newXMLNode("Envelope", parent=pointBounded, namespace = "gml")
        addAttributes(pointEnvelope, srsDimension = 2, srsName = srsName)
        addChildren(pointEnvelope, newXMLNode("lowerCorner", paste(addresscoordpoint, collapse = " "), namespace = "gml"))
        addChildren(pointEnvelope, newXMLNode("upperCorner", paste(addresscoordpoint, collapse = " "), namespace = "gml"))
        addChildren(pointNode, newXMLNode("GEOBJ_ID", currfidother, namespace = "eing"))
        addChildren(pointNode, newXMLNode("OBJ_FELS", "AD01", namespace = "eing"))
        addChildren(pointNode, newXMLNode("RETEG_ID", 52, namespace = "eing"))
        addChildren(pointNode, newXMLNode("RETEG_NEV", "Címkoordináták" , namespace = "eing"))
        addChildren(pointNode, newXMLNode("JOGI_STATUSZ", namespace = "eing"))
        addChildren(pointNode, newXMLNode("MODOSITAS_DATUM", namespace = "eing"))
        addChildren(pointNode, newXMLNode("TELEPULES_ID", TelepulesId, namespace = "eing"))
        addChildren(pointNode, newXMLNode("FEKVES", Fekves, namespace = "eing"))
        addChildren(pointNode, newXMLNode("HRSZ", parcelhrsz, namespace = "eing"))
        addChildren(pointNode, newXMLNode("FELIRAT", 1, namespace = "eing"))
        addChildren(pointNode, newXMLNode("SZINT", 0, namespace = "eing"))
        addChildren(pointNode, newXMLNode("IRANY", textangle, namespace = "eing"))
        addChildren(pointNode, newXMLNode("PONTSZAM", 1, namespace = "eing"))
        addChildren(pointNode, newXMLNode("PONTKOD", 5411, namespace = "eing"))
        addChildren(pointNode, newXMLNode("FRSZ_ID", currfid[1], namespace = "eing"))
        addChildren(pointNode, newXMLNode("JELKULCS", 195, namespace = "eing"))
        addChildren(pointNode, newXMLNode("KCR_ID", 16554, namespace = "eing"))
        pointGeometry <- newXMLNode("geometry", parent=pointNode, namespace = "eing")
        pointPoint <- newXMLNode("Point", parent=pointGeometry, namespace = "gml")
        addAttributes(pointPoint, srsDimension = 2, srsName = srsName)
        addChildren(pointPoint, newXMLNode("pos", paste(addresscoordpoint, collapse = " "), namespace = "gml"))
    }
### Points generation
    ## Initial point id
    pontszam <- 50000 + round(runif(1)*10^4)
    for(actualPointsRowNr in 1:nrow(points)) {
        coords.matrix <- st_coordinates(points[actualPointsRowNr,])[, c("X","Y")]
        for(actualpoints in 1:nrow(coords.matrix)) {
            currfidother <- currfidother + sample(1:5, 1)
            actualpoint <- coords.matrix[actualpoints,]
            pointNode <- newXMLNode("RESZLETPONTOK", parent=metadataNode, namespace = "eing")
            addAttributes(pointNode, "gml:id" = paste0("fid-", currfidother))
            pointBounded <- newXMLNode("boundedBy", parent=pointNode, namespace = "gml")
            pointEnvelope <- newXMLNode("Envelope", parent=pointBounded, namespace = "gml")
            addAttributes(pointEnvelope, srsDimension = 2, srsName = srsName)
            addChildren(pointEnvelope, newXMLNode("lowerCorner", paste(actualpoint, collapse = " "), namespace = "gml"))
            addChildren(pointEnvelope, newXMLNode("upperCorner", paste(actualpoint, collapse = " "), namespace = "gml"))
            addChildren(pointNode, newXMLNode("GEOBJ_ID", currfidother, namespace = "eing"))
            PointDATcode <- points[actualPointsRowNr,]$OBJ_FELS
            addChildren(pointNode, newXMLNode("OBJ_FELS", PointDATcode, namespace = "eing"))
            addChildren(pointNode, newXMLNode("RETEG_ID", 6, namespace = "eing"))
            addChildren(pointNode, newXMLNode("RETEG_NEV", "Részletpontok" , namespace = "eing"))
            addChildren(pointNode, newXMLNode("JOGI_STATUSZ", namespace = "eing"))
            addChildren(pointNode, newXMLNode("MODOSITAS_DATUM", namespace = "eing"))
            addChildren(pointNode, newXMLNode("FELIRAT", pontszam, namespace = "eing"))
            addChildren(pointNode, newXMLNode("SZINT", 0, namespace = "eing"))
            addChildren(pointNode, newXMLNode("IRANY", textangle, namespace = "eing"))
            addChildren(pointNode, newXMLNode("MAGASSAG", 0, namespace = "eing"))
            addChildren(pointNode, newXMLNode("PONTSZAM", pontszam, namespace = "eing"))
            if(PointDATcode == "AC01") {
                PointNumCode <- 4195
            } else {
                UntilBuilding <- 1 + length(currfid) # Parcel corner at left and rigt in every new
                if(PointDATcode == "AC02" & actualpoints <= UntilBuilding) {
                    PointNumCode <- 4295
                } else {
                    if(PointDATcode == "AC03") {
                        PointNumCode <- 4395
                    } else {
                    PointNumCode <- 4236
                    }
                }
            }
            addChildren(pointNode, newXMLNode("PONTKOD", PointNumCode, namespace = "eing"))
            addChildren(pointNode, newXMLNode("JELKULCS", 0, namespace = "eing"))
            pointGeometry <- newXMLNode("geometry", parent=pointNode, namespace = "eing")
            pointPoint <- newXMLNode("Point", parent=pointGeometry, namespace = "gml")
            addAttributes(pointPoint, srsDimension = 2, srsName = srsName)
            addChildren(pointPoint, newXMLNode("pos", paste(actualpoint, collapse = " "), namespace = "gml"))
            pontszam <- pontszam + sample(1:5, 1)
        } # For loop actual points
        currfidother <- currfidother + 6 # Prevent overlaping
    } # For loop actualPointsRowNr
### Text preocessing
    if(any(DATclass == "T")) {
        textnum <- nrow(texts)
        currfidother <- currfid[1] + sample(100:110, 1)
        texts$FID <- currfidother + 1:textnum
        for(acttextrow in 1:textnum) {
            actualtext <- texts[acttextrow, ]
            textpoint <- round(st_coordinates(actualtext),3)
        textNode <- newXMLNode("FELIRATOK", parent=metadataNode, namespace = "eing")
            addAttributes(textNode, "gml:id" = paste0("fid-", actualtext$FID))
        pointBounded <- newXMLNode("boundedBy", parent=textNode, namespace = "gml")
        pointEnvelope <- newXMLNode("Envelope", parent=pointBounded, namespace = "gml")
        addAttributes(pointEnvelope, srsDimension = 2, srsName = srsName)
        addChildren(pointEnvelope, newXMLNode("lowerCorner", paste(textpoint, collapse = " "), namespace = "gml"))
        addChildren(pointEnvelope, newXMLNode("upperCorner", paste(textpoint, collapse = " "), namespace = "gml"))
            addChildren(textNode,
                        newXMLNode("GEOBJ_ID", actualtext$FID, namespace = "eing"))
        addChildren(textNode, newXMLNode("OBJ_FELS", actualtext$OBJ_FELS, namespace = "eing"))
        addChildren(textNode, newXMLNode("RETEG_ID", 2, namespace = "eing"))
        addChildren(textNode, newXMLNode("RETEG_NEV", "Feliratok" , namespace = "eing"))
            addChildren(textNode, newXMLNode("JOGI_STATUSZ", namespace = "eing"))
            addChildren(textNode, newXMLNode("MODOSITAS_DATUM", namespace = "eing"))
        addChildren(textNode, newXMLNode("TELEPULES_ID", TelepulesId, namespace = "eing"))
        actualHRSZ <- st_drop_geometry(actualtext[,"HRSZ", drop = TRUE])
        if(actualHRSZ != "") {
            addChildren(textNode, newXMLNode("HRSZ", actualHRSZ, namespace = "eing"))
        } else {
            addChildren(textNode, newXMLNode("HRSZ", namespace = "eing"))
        }
        addChildren(textNode, newXMLNode("FELIRAT",
                                         st_drop_geometry(actualtext[, "FELIRAT", drop = TRUE]),
                                         namespace = "eing"))
        addChildren(textNode, newXMLNode("SZINT", 0, namespace = "eing"))
        addChildren(textNode, newXMLNode("IRANY",
                                         actualtext$IRANY,
                                         namespace = "eing"))
        addChildren(textNode, newXMLNode("FRSZ_ID", currfid[1], namespace = "eing"))
        pointGeometry <- newXMLNode("geometry", parent=textNode, namespace = "eing")
        pointPoint <- newXMLNode("Point", parent=pointGeometry, namespace = "gml")
        addAttributes(pointPoint, srsDimension = 2, srsName = srsName)
            addChildren(pointPoint, newXMLNode("pos",
                                               paste(textpoint, collapse = " "),
                                               namespace = "gml"))
        } # end text for
    } # End text
### Save gml
    if(is.null(file)) {
        saveXML(doc, encoding = "UTF-8")
    } else {
        cat(saveXML(doc, prefix='<?xml version="1.0" encoding="UTF-8" standalone="no"?>'), file = file)
    }
}
