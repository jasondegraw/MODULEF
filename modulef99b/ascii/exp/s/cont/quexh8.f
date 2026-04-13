      SUBROUTINE QUEXH8
C
C***********************************************************************
C     BUT : QUESTIONS E EXPLICAS DE GYPT04 (COMPLEMENT).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER       EXPLIC(20)*660,QUESTI(20)*132
      COMMON /PARLAR/ QUESTI,EXPLIC
C
      QUESTI( 1) = '(''  NUMERO DEL NOS ?'')'
      QUESTI( 2) = '(''  NUMERO DEL GRAS DE LIBERTAT ?'')'
      QUESTI( 3) = '(''  FORCA IMPAUSADA ?'')'
*
      QUESTI(11) = '(''  NUMERO DU NOEUD ?'')'
      QUESTI(12) = '(''  NUMERO DU DEGRE DE LIBERTE ?'')'
      QUESTI(13) = '(''  FORCE IMPOSEE ?'')'
C
      EXPLIC( 1) = '(''  NUMERO DEL NOS QU''''AL MENS UN DE SOS GRASES D
     .E LIBERTAT ES CARGAT''/''  SE LO SON LOS DOS, BALHAR LO NUMERO DEL
     . NOS DOS COPS...'')'
      EXPLIC( 2) = '(''  NUMERO 1 PER LO G.-L. EN X,''/''  NUMERO 2 PER 
     .LO G.-L. EN Y.'')'
      EXPLIC( 3) = '(''  VALOR (REAL S.P.) DE LA FORCA IMPAUSADA EN AQUE
     .STE GRA DE LIBERTAT'')'
*
      EXPLIC(11) = '(''  NUMERO DU NOEUD DONT AU MOINS UN DE SES DEGRES 
     .DE LIBERTE EST CHARGE''/''  SI LES DEUX LE SONT, DONNER LE NUMERO 
     .DU NOEUD DEUX FOIS...'')'
      EXPLIC(12) = '(''  NUMERO 1 POUR LE D.-L. EN X,''/''  NUMERO 2 POU
     .R LE D.-L. EN Y.'')'
      EXPLIC(13) = '(''  VALEUR (REEL S.P.) DE LA FORCE IMPOSEE EN CE DE
     .GRE DE LIBERTE'')'
C
      END
