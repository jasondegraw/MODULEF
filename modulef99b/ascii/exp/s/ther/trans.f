      SUBROUTINE TRANS(X,Y,F11,F12,F21,F22,DELTA)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCUL DES VALEURS DES 4 COEFFICIENTS DE LA MATRICE
C      JACOBIENNE DE LA TRANSFORMATION Q1 CARRE UNITE-ELEMENT COURANT
C      AUX NEUFS POINTS DE GAUSS. ELEMENT DROIT.
C
C ENTREE:
C        X,Y:TABLEAUX DES COORDONNEES DES POINTS
C SORTIE:
C        FIJ: LES COEFFICIENTS
C        DELTA: LA VALEUR DU JACOBIEN.
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C     PROGRAMMEUR: B CARDOT    .INRIA.  07.85
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION X(*),Y(*),F11(*),F12(*),F21(*),F22(*),DELTA(*),
     +          COOR(2,9),A(3,2),COO1(3)
C
C CALCUL DES COORDONNEES DES POINTS DE GAUSS
C
      COO1(1)=SQRT(3./5.)/2.
      COO1(2)=0.5
      COO1(3)=0.5+COO1(1)
      COO1(1)=0.5-COO1(1)
      K=0
      DO 2 I=1,3
         DO 1 J=1,3
         K=K+1
         COOR(1,K)=COO1(J)
         COOR(2,K)=COO1(I)
    1    CONTINUE
    2 CONTINUE
C
C
      A(1,1)=X(4)-X(1)
      A(1,2)=Y(4)-Y(1)
      A(2,1)=X(1)-X(2)
      A(2,2)=Y(1)-Y(2)
      A(3,1)=X(3)-X(4)+A(2,1)
      A(3,2)=Y(3)-Y(4)+A(2,2)
C
C
C CALCUL DE FIJ ET DE DELTA POUR CHAQUE POINT DE GAUSS
C
      DO 3 K=1,9
      F22(K)=A(1,2)+A(3,2)*COOR(1,K)
      F21(K)=-A(2,2)+A(3,2)*COOR(2,K)
      F12(K)=+A(1,1)+A(3,1)*COOR(1,K)
      F11(K)=-A(2,1)+A(3,1)*COOR(2,K)
C
      DELTA(K)=F11(K)*F22(K)-F12(K)*F21(K)
    3 CONTINUE
      END
