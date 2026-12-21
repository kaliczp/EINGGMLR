BuildFoldkonyv <- function(fulldf, file = NULL, TelepulesId = 1201) {
    require(XML)

    ## HRSZ extraction
    hrszs <- unique(fulldf[, "HRSZ", drop = TRUE])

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

    newXMLNode("fekves", "KULTERULET", parent = azonosito)
    newXMLNode("hrsz", akthrsz, parent = azonosito)

    ## Owner
    tullap2 <- newXMLNode("tullap2Bejegyzesek", parent = ingatlanDTO)
    newXMLNode("bejegyzesSorszam", "6", parent = tullap2)
    newXMLNode("bejegyzesSzovegesTartalmaBejegyzesTargya", "Tulajdonjog", parent = tullap2)
    jogosult <- newXMLNode("jogosult", parent = tullap2)
    newXMLNode("type", "TERMESZETES_SZEMELY", parent = jogosult)
    adat <- newXMLNode("adat", parent = jogosult)
    newXMLNode("szuletesiCsaladnev", "Kis", parent = adat)
    newXMLNode("szuletesiUtonev1", "István", parent = adat)

    ## Save file
    if(is.null(file)) {
        file <- "foldkonyv_general.xml"
    }
    saveXML(doc, file = file, encoding = "UTF-8")
}
