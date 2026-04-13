      SUBROUTINE PRTABL (M,NOM,IMPRE)
C ----------------------------------------------------------------------
C     BUT : IMPRIMER LE TABLEAU NOM STOKE DANS M
C ----------------------------------------------------------------------
C     IN :
C          M     SUPER TABLEAU
C          NOM   NOM D'UN TABLEAU ALLOUE PAR ADRESS OU READRE
C          IMPRE PARAMETRE D'IMPRESSION
C                 0  RIEN
C                 1   5 LIGNES
C                 2  10 '
C                 3  15 '
C                 4  30 '
C                 5  40 '
C                 6  50 '
C                 7  60 '
C                 8  80 '
C                 9 100 '
C                10  TOUT LE TABLEAU
C ----------------------------------------------------------------------
C      INRIA  HECHT FREDERIC   1982
C ----------------------------------------------------------------------
      CHARACTER*4 NOM
      DIMENSION M(*)
      COMMON /UNITES/LECTEU,IMPRIM,FILL(30)
  101 FORMAT(' LE TABLEAU ',A4,' N EXISTE PAS ( S.P PRTABL )')
      CALL TROUVE (ITYPE,NOM,I,LG,NUMC,M)
      IF(I.EQ.0) GOTO 10
      CALL PRTAB0 (M(I),M(I),M(I),NOM,LG,ITYPE,I,IMPRE)
      RETURN
   10 WRITE (IMPRIM,101) NOM
      END
