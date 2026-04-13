      SUBROUTINE INIDEL (DEL)
C
C***********************************************************************
C     BUT : INITIALISATION DU VECTEUR DEL DE GAUSS-SEIDEL/AITKEN.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      DOUBLE PRECISION DEL (NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
C
      DO 1 I=1,NTDL
    1 DEL(I) = 1.0D15
C
      END
