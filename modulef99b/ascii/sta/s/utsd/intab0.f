      SUBROUTINE INTAB0(NOMSD,NIVSD,NTBASD,NTAB0)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : INITIALISER LES 32 VARIABLES DU TABLEAU NTAB0 , TABLEAU 0
C  ---   DE LA SD NOMSD DE NIVEAU NIVSD QUI A NTBASD TABLEAUX ASSOCIES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA  OCTOBRE 1977
C  ...................................................................
      CHARACTER*4 NOMSD
      DIMENSION NTAB0(32)
      COMMON/TRAVA1/NZ(33)
C
      DO 1 I=1,28
         NTAB0(I) = NZ(I)
    1 CONTINUE
      NTAB0(29) = ICHAR4(NOMSD)
      NTAB0(30) = NIVSD
      NTAB0(31) = 0
      NTAB0(32) = NTBASD
      END
