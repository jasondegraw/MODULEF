      SUBROUTINE COPSIG (NTAE,DTAE,LONG,NBREMO,SIGMAE)
C
C***********************************************************************
C     BUT : RECUPERATION DES CONTRAINTES DANS UN TABLEAU SIGMA(4,NE)
C           REEL SIMPLE PRECISION.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, MARS 1991                    :
C-----------------------------------------------------------------------
C
      LOGICAL          AXISYM
      INTEGER          NTAE(*)
      REAL             SIGMAE(4)
      DOUBLE PRECISION DTAE(*)
      COMMON /CTFLOG/  CTFLO1,AXISYM,CTFLO2(13)
C
      CALL TYPMOT (NTAE(7),NBRE)
      IA = NTAE(3)/NBRE
      NC = (LONG*NBREMO-NTAE(3))/NBRE
      IF (.NOT.AXISYM)  THEN
         DO 1 I=1,NC
    1    SIGMAE(I) = SNGL (DTAE(IA+I))
      ELSE
         SIGMAE(1) = SNGL (DTAE(IA+2))
         SIGMAE(2) = SNGL (DTAE(IA+1))
         SIGMAE(3) = SNGL (DTAE(IA+4))
         SIGMAE(4) = SNGL (DTAE(IA+3))
      END IF
C
      END
