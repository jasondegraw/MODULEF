      SUBROUTINE DEPLIM (BDCL3,BDCL4,SMCL)
C
C***********************************************************************
C     BUT : INTRODUCTION DES DEPLACEMENTS IMPOSES NON NULS DANS LE
C           SECOND MEMBRE, EN REPERES (X,Y).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL          CLIMNN
      INTEGER          BDCL3(3,*)
      DOUBLE PRECISION BDCL4(*),SMCL(*)
      COMMON /CTFPAR/  CTFPA1(3),NB,CTFPA2(11)
      COMMON /CTFLOG/  CTFLO1(14),CLIMNN
C
      IF (.NOT.CLIMNN)  RETURN
      DO 1 I=1,NB
      IEQ       = 2*(BDCL3(2,I) - 1) + BDCL3(3,I)
    1 SMCL(IEQ) = BDCL4(I)
C
      END
