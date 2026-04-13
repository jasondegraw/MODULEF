      SUBROUTINE ABD(B,A,D,DET)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CALCUL DU PRODUIT A*B POUR L'ELEMENT MIXT HJJ1
C
C  PARAMETRES D'ENTREE
C  B     : TABLEAU B(3,6)
C  A     : TABLEAU A(3,3)
C  D     : COEFFICIENT D'ELASTICITE
C  DET   : DETERMINANT DE LA TRANSFORMATION AFFINE
C  PARAMETRES RESULTATS
C  B     : TABLEAU PRODUIT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMER: D.MARINI, LAN-CNR PAVIA ET IRIA, JANVIER 1980
C ....................................................................
      DOUBLE PRECISION A,B,AA,VET,D,DET,COF
      DIMENSION B(3,*),A(3,*),VET(3)
      COF=2./DET
      DO 4 IC=1,6
      DO 2 IR=1,3
      AA=0.
      DO 1 ICA=1,3
    1 AA=AA+A(IR,ICA)*B(ICA,IC)
      VET(IR)=AA
    2 CONTINUE
      DO 3 I=1,3
    3 B(I,IC)=VET(I)*COF
    4 CONTINUE
      END
