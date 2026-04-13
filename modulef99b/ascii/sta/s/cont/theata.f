      DOUBLE PRECISION FUNCTION THEATA (X,Y)
C
C***********************************************************************
C     BUT : CALCUL DES ANGLES THETA1, THETA2 POUR LES CHARGEMENTS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      DOUBLE PRECISION X,Y
C
      IF (DABS (X).LT.1.D-10)  THEN
         THEATA = 0.D0
      ELSE IF (DABS (Y).LT.1.D-10)  THEN
         THEATA = .5D0*DACOS (-1.D0)
      ELSE
         THEATA = DATAN (X/Y)
      END IF
C
      END
