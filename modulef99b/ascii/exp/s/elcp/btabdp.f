      SUBROUTINE BTABDP(D,DET,A,B,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT   : CALCUL DU PRODUIT TRANSPOSE(B)*A*B POUR L'ELEMENT MIXT HHJ1
C
C PARAMETRES D'ENTREE
C D     : COEFFICIENT D'ELASTICITE
C DET   : DETERMINANT DE LA TRANSFORMATION AFFINE
C A     : MATRICE A  (A(3,3))
C B     : MATRICE B  (B(3,6))
C PARAMETRES RESULTATS
C AE    : TABLEAU RESULTATS. SEULE LA PARTIE TRIANGULAIRE
C         SUPERIEURE EST STOCKEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: D.MARINI, LAN-CNR, PAVIA ET IRIA, JANVIER 1980
C ....................................................................
      DOUBLE PRECISION A,B,AE,DET,D,COF,CONTR,A1,AA
      DIMENSION A(3,*),B(3,*),AE( *),CONTR(6,6)
      DO 3 KI=1,6
      DO 3 KJ=1,6
      A1=0.
      DO 2 J=1,3
      AA=0.
      DO 1 I=1,3
    1 AA=AA+B(I,KI)*A(I,J)
    2 A1=A1+AA*B(J,KJ)
      CONTR(KI,KJ)=A1
    3 CONTINUE
      COF=2.*D/DET
      K=0
      DO 5 KI=1,6
      DO 4 KJ=1,KI
      K=K+1
      AE(K)=CONTR(KI,KJ)*COF
    4 CONTINUE
    5 CONTINUE
      END
