<?xml version="1.0" encoding="utf-8"?>
<xsl:stylesheet version="1.0"
                xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:fo="http://www.w3.org/1999/XSL/Format">

  <!-- Template for process Fekves -->
  <xsl:template name="formatFekves">
    <xsl:param name="ertek"/>
    <xsl:choose>
      <xsl:when test="$ertek = 'KULTERULET'">Külterület
      </xsl:when>
      <xsl:when test="$ertek = 'BELTERULET'">Belterület
      </xsl:when>
      <xsl:when test="$ertek = 'ZARTKERT'">Zártkert
      </xsl:when>
      <xsl:otherwise>
        <xsl:value-of select="$ertek"/>
      </xsl:otherwise>
    </xsl:choose>
  </xsl:template>

  <xsl:template match="/">
    <fo:root font-family="DejaVu Sans">

      <fo:layout-master-set>
        <!-- First page -->
        <fo:simple-page-master master-name="first-page"
                               page-height="29.7cm"
                               page-width="21cm"
                               margin="2cm">
          <fo:region-body
              margin-top="4.8cm"
              margin-bottom="1cm"/>
          <fo:region-before
              region-name="first-before"
              extent="4.8cm"/>
          <fo:region-after extent="0.8cm"/>
        </fo:simple-page-master>
        <!-- Other pages -->
        <fo:simple-page-master master-name="other-pages"
                               page-height="29.7cm"
                               page-width="21cm"
                               margin="2cm">
          <fo:region-body margin-top="2cm" margin-bottom="1cm"/>
          <fo:region-before
              region-name="rest-before"
              extent="1.5cm"/>
          <fo:region-after extent="0.8cm"/>
        </fo:simple-page-master>

        <!-- Pages order -->
        <fo:page-sequence-master master-name="document-stream">
          <fo:repeatable-page-master-alternatives>
            <fo:conditional-page-master-reference master-reference="first-page" page-position="first"/>
            <fo:conditional-page-master-reference master-reference="other-pages" page-position="rest"/>
          </fo:repeatable-page-master-alternatives>
        </fo:page-sequence-master>
      </fo:layout-master-set>

      <fo:page-sequence master-reference="document-stream">
        <!-- Header definition -->
        <fo:static-content flow-name="first-before">

          <fo:block font-size="12pt"
                    font-weight="bold">
            Soproni Egyetem, Erdőmérnöki Kar
          </fo:block>
          <fo:block font-size="12pt"
                    font-weight="bold">
            Geomatikai és Kultúrmérnöki Intézet
          </fo:block>
          <fo:block font-size="10pt"
                    space-after="0.3cm">
            9400 Sopron, Bajcsy-Zs. u. 4.
          </fo:block>

          <!-- Start content -->
          <fo:block font-size="14pt"
                    font-weight="bold"
                    text-align="center"
                    space-after="0.2cm">
            FÖLDMÉRÉSI FÖLDKÖNYV
          </fo:block>

          <fo:block font-size="12pt"
                    text-align="center"
                    space-after="0.2cm">
            Ügyazonosító: FADATSZOLG
          </fo:block>

          <fo:block font-size="12pt"
                    text-align="center">
            2026.12.24. 08:00:00
          </fo:block>

          <!-- Double line -->
          <fo:block border-bottom="0.5pt solid black"
                    margin-top="0.2cm"/>
          <fo:block border-bottom="0.5pt solid black"
                    margin-top="0.05cm"/>

        </fo:static-content>

        <fo:static-content flow-name="rest-before">

          <fo:table table-layout="fixed" width="100%">
            <fo:table-column column-width="70%"/>
            <fo:table-column column-width="30%"/>

            <fo:table-body>
              <fo:table-row>
                <fo:table-cell>
                  <fo:block font-size="12pt">
                    SOE EMK GKI
                  </fo:block>
                </fo:table-cell>

                <fo:table-cell text-align="right">
                  <fo:block font-size="10pt">
                    Oldal <fo:page-number/> /
                    <fo:page-number-citation-last ref-id="vege"/>
                  </fo:block>
                </fo:table-cell>
              </fo:table-row>
            </fo:table-body>
          </fo:table>
          <fo:block border-bottom="0.5pt solid black"
                    margin-top="0.2cm"/>
          <fo:block border-bottom="0.5pt solid black"
                    margin-top="0.05cm"/>
        </fo:static-content>

        <fo:static-content flow-name="xsl-region-after">
          <fo:block text-align="center" font-size="8pt" margin-top="0.2cm">
            Soproni Egyetem – Földmérési Földkönyv Rendszer – Belső felhasználásra
          </fo:block>
        </fo:static-content>


        <fo:flow flow-name="xsl-region-body">

          <fo:block font-size="12pt" font-weight="bold" text-align="center">
            Érintett ingatlan(ok)
          </fo:block>

          <fo:block font-weight="bold" space-before="0.5cm">Ingatlanok
          </fo:block>

          <!-- Ingatlan adatok -->
          <fo:table table-layout="fixed" width="100%" space-before="0.5cm">
            <fo:table-column column-width="40%"/>
            <fo:table-column column-width="20%"/>
            <fo:table-column column-width="20%"/>
            <fo:table-column column-width="20%"/>
            <fo:table-body>
              <fo:table-row border-bottom="1pt solid black"
                            border-top="1pt solid black">
                <fo:table-cell space-after="0.5cm">
                  <fo:block>Település
                  </fo:block>
                </fo:table-cell>
                <fo:table-cell>
                  <fo:block>Fekvés
                  </fo:block>
                </fo:table-cell>
                <fo:table-cell>
                  <fo:block>HRSZ-tol
                  </fo:block>
                </fo:table-cell>
                <fo:table-cell>
                  <fo:block>HRSZ-ig
                  </fo:block>
                </fo:table-cell>
              </fo:table-row>
              <xsl:for-each select="ingatlanok/ingatlanDTO">
                <fo:table-row>
                  <fo:table-cell>
                    <fo:block>
                      <xsl:value-of select="azonosito/telepules/value"/>
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell>
                    <fo:block>
                      <xsl:call-template name="formatFekves">
                        <xsl:with-param name="ertek" select="azonosito/fekves"/>
                      </xsl:call-template>
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell>
                    <fo:block>
                      <xsl:value-of select="azonosito/hrsz"/>
                    </fo:block>
                  </fo:table-cell>
                </fo:table-row>
              </xsl:for-each>
            </fo:table-body>
          </fo:table>

          <fo:block break-before="page">
            1.
            <xsl:value-of select="ingatlanok/ingatlanDTO/azonosito/telepules/value"/>,
            <xsl:call-template name="formatFekves">
              <xsl:with-param name="ertek" select="ingatlanok/ingatlanDTO/azonosito/fekves"/>
            </xsl:call-template>
          </fo:block>

          <!-- Szimpla vonal -->
          <fo:block border-bottom="0.5pt solid black" margin-top="0.5cm" margin-bottom="0.3cm"/>

          <fo:block font-size="12pt" font-weight="bold" space-after="0.5cm">
            a) Földrészletek
          </fo:block>

          <!-- Processing of each ingatlan DTO -->
          <xsl:for-each select="ingatlanok/ingatlanDTO">
            <!-- Property identification -->
            <fo:table table-layout="fixed" width="100%" border="1pt solid black" space-after="1cm">
              <fo:table-column column-width="10%"/>
              <fo:table-column column-width="18%"/>
              <fo:table-column column-width="28%"/>
              <fo:table-column column-width="8%"/>
              <fo:table-column column-width="8%"/>
              <fo:table-column column-width="20%"/>
              <fo:table-column column-width="8%"/>
              <fo:table-body>
                <fo:table-row background-color="#f0f0f0">
                  <fo:table-cell border="1pt solid black">
                    <fo:block>HRSZ
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell number-columns-spanned="6" border="1pt solid black">
                    <fo:block>
                      <xsl:value-of select="azonosito/telepules/value"/>
                      <xsl:text>,
                      </xsl:text>
                      <xsl:call-template name="formatFekves">
                        <xsl:with-param name="ertek" select="azonosito/fekves"/>
                      </xsl:call-template>
                      <xsl:text>,
                      </xsl:text>
                      <xsl:value-of select="azonosito/hrsz"/>
                    </fo:block>
                  </fo:table-cell>
                </fo:table-row>
                <fo:table-row background-color="#f0f0f0">
                  <fo:table-cell border="1pt solid black">
                    <fo:block>
                      Cím
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell number-columns-spanned="6" border="1pt solid black">
                    <fo:block>
                      -
                    </fo:block>
                  </fo:table-cell>
                </fo:table-row>
                <fo:table-row background-color="#f0f0f0">
                  <fo:table-cell border="1pt solid black">
                    <fo:block>
                      Jel
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell border="1pt solid black">
                    <fo:block>
                      Művelési ág
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell border="1pt solid black">
                    <fo:block>
                      Kivett megnevezés
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell border="1pt solid black">
                    <fo:block>
                      Min.
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell border="1pt solid black">
                    <fo:block>
                      FMT
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell border="1pt solid black">
                    <fo:block>
                      Terület (m²)
                    </fo:block>
                  </fo:table-cell>
                  <fo:table-cell>
                    <fo:block>
                      AK
                    </fo:block>
                  </fo:table-cell>
                </fo:table-row>
              </fo:table-body>
            </fo:table>

            <!-- Ower data -->
            <xsl:for-each select="tullap2Bejegyzesek">
              <fo:table table-layout="fixed" width="100%" border="1pt solid black" space-after="0.5cm">
                <fo:table-column column-width="33%"/>
                <fo:table-column column-width="67%"/>
                <fo:table-body>
                  <!-- Head with one column -->
                  <fo:table-row background-color="#f0f0f0">
                    <fo:table-cell number-columns-spanned="2" border="1pt solid black">
                      <fo:block text-align="left">Tulajdoni lap II. rész
                      </fo:block>
                    </fo:table-cell>
                  </fo:table-row>
                  <fo:table-row>
                    <fo:table-cell background-color="#f0f0f0" border="1pt solid black">
                      <fo:block>Bejegyzés sorszáma:
                      </fo:block>
                    </fo:table-cell>
                    <fo:table-cell border="1pt solid black">
                      <fo:block>
                        <xsl:value-of select="bejegyzesSorszam"/>
                      </fo:block>
                    </fo:table-cell>
                  </fo:table-row>
                  <fo:table-row>
                    <fo:table-cell background-color="#f0f0f0" border="1pt solid black">
                      <fo:block>Bejegyző határozat:
                      </fo:block>
                    </fo:table-cell>
                    <fo:table-cell border="1pt solid black">
                      <fo:block>
                        <xsl:value-of select="bejegyzesSzovegesTartalmaBejegyzoHatarozat"/>
                      </fo:block>
                    </fo:table-cell>
                  </fo:table-row>
                  <fo:table-row>
                    <fo:table-cell background-color="#f0f0f0" border="1pt solid black">
                      <fo:block>Megnevezés
                      </fo:block>
                    </fo:table-cell>
                    <fo:table-cell border="1pt solid black">
                      <fo:block>
                        <xsl:value-of select="jogKod/value"/>
                      </fo:block>
                    </fo:table-cell>
                  </fo:table-row>
                  <fo:table-row>
                    <fo:table-cell background-color="#f0f0f0" border="1pt solid black">
                      <fo:block>Bejegyzés adatai
                      </fo:block>
                    </fo:table-cell>
                    <fo:table-cell border="1pt solid black">
                      <fo:block>
                        <xsl:value-of select="bejegyzesSzovegesTartalmaKiegeszitoadatok"/>
                      </fo:block>
                    </fo:table-cell>
                  </fo:table-row>
                  <fo:table-row>
                    <fo:table-cell background-color="#f0f0f0" border="1pt solid black">
                      <fo:block>
                        Jogosult adatai:
                      </fo:block>
                    </fo:table-cell>
                    <fo:table-cell border="1pt solid black">
                      <fo:block>
                        <!-- Decide person or institute -->
                        <xsl:choose>
                          <xsl:when test="normalize-space(jogosult/type) = 'TERMESZETES_SZEMELY'">
                            Név:
                            <xsl:value-of select="concat(jogosult/adat/viseltCsaladnev, ' ', jogosult/adat/viseltUtonev1,',')"/>
                            Születési név:
                            <xsl:value-of select="concat(jogosult/adat/szuletesiCsaladnev,
                                                  ' ',
                                                  jogosult/adat/szuletesiUtonev1,
                                                  ', ')"/>
                            Születési év:
                            <xsl:value-of select="concat(jogosult/adat/szuletesiEv, ', ')"/>
                            Anyja neve:
                            <xsl:value-of select="concat(jogosult/adat/anyjaSzuletesiCsaladnev,
                                                  ' ',
                                                  jogosult/adat/anyjaSzuletesiUtonev1)"/>
                          </xsl:when>
                          <xsl:otherwise>
                            <xsl:value-of select="jogosult/adat/teljesMegnevezes"/>
                          </xsl:otherwise>
                        </xsl:choose>
                      </fo:block>
                    </fo:table-cell>
                  </fo:table-row>
                  <fo:table-row>
                    <fo:table-cell background-color="#f0f0f0" border="1pt solid black">
                      <fo:block>
                        Jogosult címe:
                      </fo:block>
                    </fo:table-cell>
                    <fo:table-cell>
                      <fo:block>
                        <!-- Decide person or institute -->
                        <xsl:choose>
                          <xsl:when test="normalize-space(jogosult/type) = 'TERMESZETES_SZEMELY'">
			    <!-- cim variable for quick search -->
			    <xsl:variable name="cim" select="jogosult/adat/allandoLakcim"/>
			    <xsl:value-of select="normalize-space($cim/iranyitoszam)"/>
			    <xsl:text> </xsl:text>
			    <xsl:value-of select="normalize-space($cim/telepules)"/>
			    <xsl:text>, </xsl:text>
			    <xsl:value-of select="normalize-space($cim/kozteruletNev)"/>
			    <!-- Optional fields -->
			    <xsl:if test="normalize-space($cim/kozteruletJelleg) != ''">
			      <xsl:text> </xsl:text>
			      <xsl:value-of select="normalize-space($cim/kozteruletJelleg)"/>
			    </xsl:if>
			    <xsl:if test="normalize-space($cim/hazszam) != ''">
			      <xsl:text> </xsl:text>
			      <xsl:value-of select="normalize-space($cim/hazszam)"/>
			    </xsl:if>
                          </xsl:when>
                          <xsl:otherwise>
                            <xsl:value-of select="concat(jogosult/adat/szekhelyCim/iranyitoszam,
                                                  ' ',
                                                  jogosult/adat/szekhelyCim/telepules,', ',
                                                  jogosult/adat/szekhelyCim/kozteruletNev
                                                  )"/>
                          </xsl:otherwise>
                        </xsl:choose>
                      </fo:block>
                    </fo:table-cell>
                  </fo:table-row>
                </fo:table-body>
              </fo:table>
            </xsl:for-each>
          </xsl:for-each>
          <fo:block id="vege"/>
        </fo:flow>
      </fo:page-sequence>
    </fo:root>
  </xsl:template>
</xsl:stylesheet>
