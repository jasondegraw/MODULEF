      SUBROUTINE SUPSFR (G,GI)
C
C***********************************************************************
C     BUT : RECHERCHE DU PLUS GRAND DES SEUILS DE GLISSEMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      DOUBLE PRECISION G(NBNF),GI(NBNF),GMX,SUP,SUPI
      COMMON /CTFPAR/  CTFPA1(8),NBNF,CTFPA2(6)
      COMMON /CTFMMG/  IBID2,CTFMM1(3),SUP,CTFMM2(5)
C
      GMX = G(1)
      DO 1 I=2,NBNF
      IF (G(I).GT.GMX)  GMX = G(I)
    1 CONTINUE
      IF (GMX.LT.1.D-10)  GMX = 1.D0
C
      SUP = 0.D0
      DO 2 I=1,NBNF
      SUPI = DABS ((G(I)-GI(I))/GMX)
      IF (SUPI.GT.SUP)  SUP = SUPI
    2 CONTINUE
C
      END
