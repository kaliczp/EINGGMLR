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
        <fo:simple-page-master master-name="A4"
                               page-height="29.7cm"
                               page-width="21cm"
                               margin-top="2cm"
                               margin-bottom="2cm"
                               margin-left="2cm"
                               margin-right="2cm">
          <!-- Regions declaration -->
          <fo:region-body margin-top="1.5cm" margin-bottom="1cm"/>
          <fo:region-before extent="1.5cm"/>
        </fo:simple-page-master>
      </fo:layout-master-set>

      <fo:page-sequence master-reference="A4">
              <!-- Header definition -->
              <fo:static-content flow-name="xsl-region-before">
                <fo:table table-layout="fixed" width="100%">
                  <fo:table-column column-width="50%"/>
                  <fo:table-column column-width="50%"/>
                  <fo:table-body>
                    <fo:table-row>
                      <fo:table-cell>
                        <fo:block>Soproni Egyetem, EMK, GKI</fo:block>
                      </fo:table-cell>
                      <fo:table-cell text-align="right">
                        <fo:block>
                            <fo:page-number/> / <fo:page-number-citation-last ref-id="vege"/>
                        </fo:block>
                      </fo:table-cell>
                    </fo:table-row>
                  </fo:table-body>
                </fo:table>
              </fo:static-content>

              <fo:flow flow-name="xsl-region-body">
                    <fo:block font-size="14pt" font-weight="bold" text-align="center" space-after="0.2cm">
                        FÖLDMÉRÉSI FÖLDKÖNYV
                    </fo:block>

                    <fo:block font-size="12pt" text-align="center" space-after="0.2cm">
                      Ügyazonosító: FADATSZOLG
                    </fo:block>

                    <fo:block font-size="12pt" text-align="center">
                      2026.12.24. 08:00:00
                    </fo:block>

                    <!-- Double line -->
                    <fo:block border-bottom="0.5pt solid black" margin-top="0.2cm"/>
                    <fo:block border-bottom="0.5pt solid black" margin-top="0.05cm" margin-bottom="0.3cm"/>

                    <fo:block font-size="12pt" font-weight="bold" text-align="center">
                      Érintett ingatlan(ok)
                    </fo:block>

                    <fo:block font-weight="bold" space-before="0.5cm">Ingatlanok
                    </fo:block>

                    <!-- Ingatlan adatok -->
                         <fo:table table-layout="fixed" width="100%" border="0.5pt solid black" space-after="1cm">
                           <fo:table-column column-width="40%"/>
                           <fo:table-column column-width="20%"/>
                           <fo:table-column column-width="20%"/>
                           <fo:table-column column-width="20%"/>
                           <fo:table-body>
                             <fo:table-row>
                               <fo:table-cell>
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

                    <fo:block break-before="page" font-size="14pt" font-weight="bold" space-after="0.3cm">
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
				   <xsl:text>, </xsl:text>
                                   <xsl:call-template name="formatFekves">
                                     <xsl:with-param name="ertek" select="azonosito/fekves"/>
                                   </xsl:call-template>
				   <xsl:text>, </xsl:text>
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
                                   Terület (m2)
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
                                <xsl:value-of select="concat(jogosult/adat/allandoLakcim/iranyitoszam,
                                                      ' ',
                                                      jogosult/adat/allandoLakcim/telepules,', ',
                                                      jogosult/adat/allandoLakcim/kozteruletNev
                                                      )"/>
                              </fo:block>
                            </fo:table-cell>
                          </fo:table-row>
                        </fo:table-body>
                      </fo:table>
                    </xsl:for-each>
                    <fo:block break-after="page"/>
                  </xsl:for-each>
                </fo:flow>
            </fo:page-sequence>
     </fo:root>
  </xsl:template>
</xsl:stylesheet>
