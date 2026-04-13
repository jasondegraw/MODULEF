      SUBROUTINE CODCLP(C,P)
      REAL P(4)
      INTEGER C(4)
C     CALCUL LE CODE  DU POINT P  POUR CLIPPING  CONIQUE
      INTEGER I

      DO 1 I=1,4
1     C(I)=0
      IF( P(1).LT.-P(3))C(1)=1
      IF( P(1).GT. P(3))C(2)=1
      IF( P(2).LT.-P(3))C(3)=1
      IF( P(2).GT. P(3))C(4)=1
      END
