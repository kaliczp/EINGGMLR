BuildFoldkonyv <- function(fulldf, file = NULL, TelepulesId = 1201, Names = NULL) {
    require(XML)

    ## HRSZ extraction
    hrszs <- unique(fulldf[, "HRSZ", drop = TRUE])
    ## Area
    parcelArea <- round(st_area(fulldf[1,"HRSZ"]))
    ## Cadastre Income
    cadastrInc <- "11,19"
    ## Get landcover
    QualText <- fulldf[fulldf$HRSZ == hrszs[1] & fulldf$OBJ_FELS == "BF01", "FELIRAT", drop = TRUE]
    muvagChar <- unlist(strsplit(QualText, split = " "))
    muvagIndex <- match(muvagChar[1], MuvagLookup$charcode)
    muvagName <- MuvagLookup[muvagIndex, "Name"]
    ## Quality class
    qualclass <- muvagChar[2]
    ## Names
    if(is.null(Names)) {
        Names <- generateNames(length(hrszs))
    }

    ## Document root
    doc <- newXMLDoc()
    root <- newXMLNode("ingatlanok", doc = doc)

    ## Type
    newXMLNode("masolatTartalma", "SZEMLE", parent = root)

    akthrsz <- hrszs[1]
    ## Data of property
    ingatlanDTO <- newXMLNode("ingatlanDTO", parent = root)
    azonosito <- newXMLNode("azonosito", parent = ingatlanDTO)
    newXMLNode("telepules",
               newXMLNode("value", "Sopron"),
               newXMLNode("globalId", TelepulesId),
               parent = azonosito)

    ## Rural or not
    if(fulldf[1,"OBJ_FELS", drop = TRUE] == "BD02") {
        newXMLNode("fekves", "KULTERULET", parent = azonosito)
    } else {
        newXMLNode("fekves", "BELTERULET", parent = azonosito)
    }
    newXMLNode("hrsz", akthrsz, parent = azonosito)

    ingatlantype <- newXMLNode("ingatlanTipus", parent = ingatlanDTO)
    newXMLNode("value", "Földrészlet", parent = ingatlantype)

    ## Basic data
    basicdata <- newXMLNode("alapadatok", parent = ingatlanDTO)
    newXMLNode("type", "FOLDRESZLET", parent = basicdata)
    newXMLNode("albetetSzam", 0, parent = basicdata)
    ## Reg. number
    hatarozat <- newXMLNode("bejegyzoHatarozat", parent = basicdata)
    newXMLNode("hatarozatszam",
               paste(
                   sample(88888:99999, 1),
                   sample(1996:2020, 1),
                   sep = "/"),
               parent = hatarozat)
    newXMLNode("kataszteriJovedelem", cadastrInc, parent = basicdata)
    newXMLNode("terulet", parcelArea, parent = basicdata)

    ## SubParcels
    alreszl <- newXMLNode("alreszletek", parent = basicdata)
    muvag <- newXMLNode("muvelesiAg", parent = alreszl)
    newXMLNode("value", muvagName, parent = muvag)
    newXMLNode("terulet", parcelArea, parent = alreszl)
    newXMLNode("kataszteriJovedelem", cadastrInc, parent = alreszl)
    hatarozat <- newXMLNode("bejegyzoHatarozat", parent = alreszl)
    newXMLNode("hatarozatszam",
               paste(
                   sample(88888:99999, 1),
                   sample(1996:2020, 1),
                   sep = "/"),
               parent = hatarozat)
    newXMLNode("jel", "TM", parent = alreszl)

    ## Quality class
    qualityclasses <- newXMLNode("minosegiOsztalyok", parent = alreszl)
    qualityclass <- newXMLNode("minosegiOsztaly", parent = qualityclasses)
    newXMLNode("value", paste(qualclass, "osztály"), parent = qualityclass)
    newXMLNode("terulet", parcelArea, parent = qualityclasses)
    newXMLNode("kataszteriJovedelem", cadastrInc, parent = qualityclasses)
    hatarozat <- newXMLNode("bejegyzoHatarozat", parent = qualityclasses)
    newXMLNode("hatarozatszam",
               paste(
                   sample(88888:99999, 1),
                   sample(1996:2020, 1),
                   sep = "/"),
               parent = hatarozat)

    ## Owner
    tullap2 <- newXMLNode("tullap2Bejegyzesek", parent = ingatlanDTO)
    newXMLNode("tullapresz", "2", parent = tullap2)
    newXMLNode("bejegyzesTipus", "JOG", parent = tullap2)
    newXMLNode("bejegyzesSorszam", "6", parent = tullap2)
    newXMLNode("bejegyzesSzovegesTartalmaBejegyzesTargya", "Tulajdonjog", parent = tullap2)
    newXMLNode("bejegyzesSzovegesTartalmaBejegyzoHatarozat",
               paste(
                   paste0(sample(1:10, 5, replace = TRUE), collapse = ""),
                   format(Sys.Date() - sample(9000:9500,1), format = "%Y.%m.%d"),
                   sep = "/")
             , parent = tullap2)
    newXMLNode("bejegyzesSzovegesTartalmaKiegeszitoadatok",
               "Jogállás: TULAJDONOS\nTulajdoni hányad: 1/1\nJogcím: adásvétel\nUtalás: II/4", parent = tullap2)
    jogkod <- newXMLNode("jogKod", parent = tullap2)
    newXMLNode("value", "Tulajdonjog", parent = jogkod)
    jogosult <- newXMLNode("jogosult", parent = tullap2)
    newXMLNode("type", "TERMESZETES_SZEMELY", parent = jogosult)
    adat <- newXMLNode("adat", parent = jogosult)
    aktName <- unlist(Names[1,])
    newXMLNode("szuletesiCsaladnev", aktName[1], parent = adat)
    newXMLNode("szuletesiUtonev1",  aktName[2], parent = adat)
    newXMLNode("viseltCsaladnev",  aktName[1], parent = adat)
    newXMLNode("viseltUtonev1",  aktName[2], parent = adat)
    MotherName <- unlist(generateNames(1, Gender = "F"))
    newXMLNode("anyjaSzuletesiCsaladnev", MotherName[1], parent = adat)
    newXMLNode("anyjaSzuletesiUtonev1",  MotherName[2], parent = adat)
    newXMLNode("szuletesiEv",  sample(1950:1980,1), parent = adat)
    lakcim <- newXMLNode("allandoLakcim", parent = adat)
    newXMLNode("telepules", "SOPRON", parent = lakcim)
    newXMLNode("iranyitoszam", 9400, parent = lakcim)
    newXMLNode("kozteruletNev", "Kis utca 5", parent = lakcim)

    ## Save file
    if(is.null(file)) {
        file <- "foldkonyv_general.xml"
    }
    saveXML(doc, file = file, encoding = "UTF-8", prefix = "")
}
