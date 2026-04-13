      SUBROUTINE VTZERO (N,M)
C
C***********************************************************************
C     BUT : MISE A ZERO D'UNE ZONE MEMOIRE M DE N MOTS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C-----------------------------------------------------------------------
C
      INTEGER M(N)
C
      DO 1 I=1,N
    1 M(I)=0
C
      END
