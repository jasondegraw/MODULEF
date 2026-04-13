      SUBROUTINE EFVI(A11,A12,A21,A22,F)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CALCUL DU TERME (F,V) POUR L'ELEMENT ASHE H31D
C  ---
C  PARAMETRES D'ENTREE
C    A11,A12,A21,A22: COEFFICIENTS DE LA TRANSFORMATION AFFINE
C
C  PARAMETRES RESULTATS
C  F    : TABLEAU RESULTATS EN DOUBLE PRECISION (9 COMPOSANTES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: D.MARINI, LAN-CNR, PAVIA ET IRIA, JANVIER 1980
C ....................................................................
      DOUBLE PRECISION F,A11,A12,A21,A22,A,B,C,A1,A2,
     +B1,B2,C1,C2
      DIMENSION F(*)
      DO 1 K=1,9
    1 F(K)=0.
      A=A11*A21
      C=A12*A21
      B=A11*A22+C
      A1=A/60.
      A2=A1+A1
      B1=B/120.
      B2=B1+B1
      C1=C/60.
      C2=3.*C1
      F(4)=A1+B2+C2
      F(5)=A1+B1+C1
      F(6)=A2+B2+C1
      END
