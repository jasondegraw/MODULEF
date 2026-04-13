      SUBROUTINE COMPR2(NUMER,LNUM,NCOMPR)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  UTILITAIRE COMPR2  . PL. GEORGE  . AOUT 81  .
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : COMPRESSER LE TABLEAU NUMER
C  ---     I.E. ELIMINER LES POINTS DOUBLES
C  ENTREE  :
C  ------
C   NUMER(.)  : LE TABLEAU A COMPRESSER
C   LNUM      : SA LONGUEUR
C  SORTIE  :
C  ------
C   NUMER(.)  : LE TABLEAU APRES COMPRESSION
C   LNUM      : SA NOUVELLE LONGUEUR
C   NCOMPR    : NOMBRE D ELEMENTS SUPPRIMES
C  ..........................................................
      DIMENSION NUMER(*)
      LNUM1 = LNUM
      NDEC  = 0
      DO 6 J=1,LNUM1
         K1    = J+NDEC
         IF (NUMER(K1) .NE. -100) GO TO 5
         JJ = J+1+NDEC
         DO 4 K=JJ,LNUM1
            NUMER(K1) = NUMER(K)
            K1    = K1 +1
    4    CONTINUE
         NUMER(LNUM1) = -100
         LNUM = LNUM -1
         NDEC = NDEC -1
    5    CONTINUE
    6 CONTINUE
      NCOMPR = LNUM1 - LNUM
      END
