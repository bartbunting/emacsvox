<?xml version="1.0" encoding="UTF-8"?>
<!--$Id$
Extract the requested DAISY pages from the start marker up to
the next page after the end marker, or the end of the book.
Preserve paragraphs that span page markers and copy each passage once.
For a contents link, extract the section identified by the fragment.
-->

<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform"
                xmlns:dtb="http://www.daisy.org/z3986/2005/dtbook/"
  xmlns:set="http://exslt.org/sets"
  version="1.0">
  <xsl:param name="start" select="1"/>
  <xsl:param name="end" select="1"/>
  <xsl:param name="base" />
  <xsl:param name="fragment" select="''"/>
  <xsl:param name="css">revstd.css</xsl:param>
  <xsl:output method="html" indent="yes" encoding="UTF-8"/>
  <xsl:key name="pageKey" match="pagenum|dtb:pagenum" use="number(text())"/>
  <xsl:variable name="first" select="key('pageKey', number($start))[1]"/>
  <xsl:variable name="last" select="key('pageKey', number($end))[1]"/>
  <xsl:variable name="stop"
                select="$last/following::*[self::pagenum or self::dtb:pagenum][1]"/>
  <xsl:variable name="start-path" select="$first/ancestor-or-self::*"/>
  <xsl:variable name="stop-path" select="$stop/ancestor-or-self::*"/>
  <xsl:template match="/">
    <xsl:variable name="section" select="(//*[@id=$fragment or @xml:id=$fragment])[1]"/>
    <html>
      <head>
        <link>
          <xsl:attribute name="type"> text/css</xsl:attribute>
          <xsl:attribute name="href" >
            <xsl:value-of select="$css"/>
          </xsl:attribute>
        </link>
        <title>
          <xsl:choose>
            <xsl:when test="$fragment != ''">
              <xsl:value-of select="$section/*[self::h1 or self::h2 or self::dtb:h1 or self::dtb:h2][1]"/>
            </xsl:when>
            <xsl:otherwise>
              <xsl:text>Pages </xsl:text>
              <xsl:value-of select="$start"/>
              <xsl:text> -- </xsl:text>
              <xsl:value-of select="$end"/>
            </xsl:otherwise>
          </xsl:choose>
          <xsl:text> from </xsl:text>
          <xsl:value-of select="/dtbook3/head/title|dtb:dtbook/dtb:book/dtb:frontmatter/dtb:doctitle"/>
        </title>
        <xsl:element name="base">
          <xsl:attribute name="href">
            <xsl:value-of select="$base"/>
          </xsl:attribute>
        </xsl:element>
      </head>
      <body>
        <xsl:variable name="pages" select="//pagenum|//dtb:pagenum"/>
        <xsl:choose>
          <xsl:when test="$fragment != ''">
            <xsl:if test="not($section)">
              <xsl:message terminate="yes">Section unavailable in this book.</xsl:message>
            </xsl:if>
            <xsl:apply-templates select="$section" mode="content"/>
          </xsl:when>
          <xsl:when test="$pages">
            <xsl:if test="not($first) or not($last) or number($start) &gt; number($end)
                          or generate-id(($first | $last)[1]) != generate-id($first)">
              <xsl:message terminate="yes">Page range unavailable in this book.</xsl:message>
            </xsl:if>
            <xsl:for-each select="/*">
              <xsl:call-template name="range"/>
            </xsl:for-each>
          </xsl:when>
          <xsl:otherwise>
            <strong>This book has no page boundary markers.</strong>
          </xsl:otherwise>
        </xsl:choose>
      </body>
    </html>
  </xsl:template>
  <!-- Recurse only into elements containing one of the two page breaks.
       Copy the complete siblings between them without repeating their children. -->
  <xsl:template name="range">
    <xsl:variable name="left" select="set:intersection(*, $start-path)"/>
    <xsl:variable name="right" select="set:intersection(*, $stop-path)"/>
    <xsl:apply-templates select="$left" mode="boundary"/>
    <xsl:if test="not(set:has-same-node($left, $right))">
      <xsl:apply-templates select="set:trailing(set:leading(node(), $right), $left)"
                           mode="content"/>
      <xsl:apply-templates select="$right" mode="boundary"/>
    </xsl:if>
  </xsl:template>

  <xsl:template match="pagenum|dtb:pagenum" mode="boundary"/>
  <xsl:template match="*" mode="boundary">
    <xsl:element name="{local-name()}">
      <xsl:copy-of select="@*"/>
      <xsl:call-template name="range"/>
    </xsl:element>
  </xsl:template>

  <xsl:template match="node()|@*" mode="content">
    <xsl:copy>
      <xsl:apply-templates select="@*|node()" mode="content"/>
    </xsl:copy>
  </xsl:template>

  <!-- EWW recognises HTML paragraph and emphasis names without the DTBook prefix. -->
  <xsl:template match="dtb:*" mode="content">
    <xsl:element name="{local-name()}">
      <xsl:apply-templates select="@*|node()" mode="content"/>
    </xsl:element>
  </xsl:template>

  <xsl:template match="pagenum|dtb:pagenum" mode="content">
    <xsl:text> </xsl:text>
    <strong><xsl:value-of select="."/></strong>
    <xsl:text> </xsl:text>
  </xsl:template>

</xsl:stylesheet>
