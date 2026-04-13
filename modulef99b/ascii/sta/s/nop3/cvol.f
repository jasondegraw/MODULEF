      SUBROUTINE CVOL(I1,I2,I3,I4,C,VO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP CVOL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     CALCUL DU VOLUME D UN TETRAEDRE
C PARAMETRES D ENTREE
C     I1 -NOEUD 1
C     I2 -NOEUD 2
C     I3 -NOEUD 3
C     I4 -NOEUD 4
C     C -TABLEAU DES COORDONNEES
C PARAMETRES DE SORTIE
C     VO -VOLUME CALCULE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C PROGRAMMEUR: MARROCCO.A  IRIA.LABORIA     JAN 1978
C
C ......................................................................
      DIMENSION C(3,*)
      X1=C(1,I1)
      Y1=C(2,I1)
      Z1=C(3,I1)
      X2=C(1,I2)
      Y2=C(2,I2)
      Z2=C(3,I2)
      X3=C(1,I3)
      Y3=C(2,I3)
      Z3=C(3,I3)
      X4=C(1,I4)
      Y4=C(2,I4)
      Z4=C(3,I4)
      Q1=-(X1-X2)*(Y3*Z4-Y4*Z3)
      Q2= (X1-X3)*(Y2*Z4-Y4*Z2)
      R1=-(X1-X4)*(Y2*Z3-Y3*Z2)
      R2=-(X2-X3)*(Y1*Z4-Y4*Z1)
      S1= (X2-X4)*(Y1*Z3-Y3*Z1)
      S2=-(X3-X4)*(Y1*Z2-Y2*Z1)
      V1=Q1+Q2+R1+R2+S1+S2
      VO=V1/6.
      END
