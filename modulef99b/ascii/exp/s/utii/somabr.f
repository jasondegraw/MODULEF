      SUBROUTINE SOMABR(I1,I2,A,B,C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P. SOMABR
C                       -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : SOMME DE 2 TABLEAUX DE I1 * I2 VARIABLES DOUBLE PRECISION
C ----  C = A + B
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET INRIA  FEVRIER 1980
C ......................................................................
      DIMENSION A(*),B(*),C(*)
C
      L = I1 * I2
            DO 1 I=1,L
            C(I) = A(I) + B(I)
    1       CONTINUE
      END
