      SUBROUTINE XYZMAX(XYZ,NUMER,LNUM,NUMERO)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  UTILITAIRE XYZMAX  . PL. GEORGE  . AOUT 81  .
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : TROUVER LE NUMERO DU POINT REALISANT LE MAX DE XYZ(.)
C  ---
C  ENTREE  :
C  ------
C   XYZ(.)    : TABLEAU DES VALEURS
C   NUMER(.)  : TABLEAU DES NUMEROS ASSOCIES ( INDICAGE INDIRECT )
C   LNUM      : LONGUEUR DE CES TABLEAUX ( LNUM = 2 AU MINIMUM)
C  SORTIE  :
C  ------
C   NUMERO    : NUMERO DU POINT ' MAX '
C  ..........................................................
      DIMENSION XYZ(*),NUMER(*)
      K = NUMER(1)
      LNUM1 = LNUM -1
      DO 1 J=1,LNUM1
         KK = NUMER(J+1)
         IF (XYZ(K) .LE. XYZ(KK)) K = KK
    1 CONTINUE
      NUMERO = K
      END
