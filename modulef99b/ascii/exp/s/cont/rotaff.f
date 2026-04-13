      SUBROUTINE ROTAFF (ALPHA,F1,F2)
C
C***********************************************************************
C     BUT : CHANGEMENT DE BASE POUR RAMENER DES COMPOSANTES DE SECOND
C           MEMBRE D'UN REPERE LOCAL (N,T) SUR LE REPERE GLOBAL (X,Y).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      DOUBLE PRECISION CC,ALPHA,F1,F2,SS,X1,X2
C
      X1 = F1
      X2 = F2
      CC = DCOS (ALPHA)
      SS = DSIN (ALPHA)
      F1 = X1*CC - X2*SS
      F2 = X1*SS + X2*CC
C
      END
