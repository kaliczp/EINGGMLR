<?xml version="1.0" encoding="utf-8"?>
<xsl:stylesheet version="1.0"
      xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
      xmlns:fo="http://www.w3.org/1999/XSL/Format">
  <xsl:template match="/">
    <fo:root>
      <fo:layout-master-set>
                <fo:simple-page-master master-name="A4" page-height="29.7cm" page-width="21cm" margin="2cm">
                    <fo:region-body/>
                </fo:simple-page-master>
            </fo:layout-master-set>

            <fo:page-sequence master-reference="A4">
                <fo:flow flow-name="xsl-region-body">
                    <fo:block font-size="16pt" font-weight="bold" text-align="center" space-after="1cm">
                        FÖLDMÉRÉSI FÖLDKÖNYV
                    </fo:block>

                    <!-- Ingatlan adatok -->
                    <xsl:for-each select="ingatlanok/ingatlanDTO">
                      <fo:block font-weight="bold" space-before="0.5cm">Érintett ingatlan:
		      </fo:block>
                        <fo:table border="0.5pt solid black" width="100%" space-after="1cm">
                            <fo:table-body>
                                <fo:table-row>
                                  <fo:table-cell>
				    <fo:block>Település:
				    </fo:block>
				  </fo:table-cell>
                                  <fo:table-cell>
				    <fo:block>
				      <xsl:value-of select="azonosito/telepules/value"/>
				    </fo:block>
				  </fo:table-cell>
                                </fo:table-row>
                                <fo:table-row>
                                  <fo:table-cell>
				    <fo:block>Helyrajzi szám:
				    </fo:block>
				  </fo:table-cell>
                                  <fo:table-cell>
				    <fo:block>
				      <xsl:value-of select="azonosito/hrsz"/>
				    </fo:block>
				  </fo:table-cell>
                                </fo:table-row>
                            </fo:table-body>
                        </fo:table>
                    </xsl:for-each>

                    <!-- Tulajdonosi adatok -->
                    <fo:block font-weight="bold">Tulajdonjogi bejegyzések:
		    </fo:block>
                    <xsl:for-each select="ingatlanok/ingatlanDTO/tullap2Bejegyzesek">
                        <fo:block space-before="0.3cm">
                          Sorszám:
			  <xsl:value-of select="bejegyzesSorszam"/> - 
                          Tulajdonjog:
			  <xsl:value-of select="jogosult/adat/szuletesiCsaladnev"/>
			  <xsl:value-of select="jogosult/adat/szuletesiUtonev1"/>
                        </fo:block>
                    </xsl:for-each>
                </fo:flow>
            </fo:page-sequence>
     </fo:root>
  </xsl:template>
</xsl:stylesheet>
