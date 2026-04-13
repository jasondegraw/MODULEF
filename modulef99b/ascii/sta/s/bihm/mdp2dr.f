      SUBROUTINE MDP2DR(X,Y,N,AE,LONG)
C *********************************************************************
C
C     CALCUL DES MATRICES ELEMENTAIRES POUR UN PROBLEME DE
C     DIRICHLET  INTERPOLATION P2  TRIANGLE  DROIT
C
C ----------------------------------------------------------------------
C     LES PARAMETRES :
C     ----------------
C     X(I),Y(I): COORDONNEES DU I-EME SOMMET
C     N        : DIMENSION  DE X,Y
C     AE       : MATRICE ELEMENTAIRE
C     LONG     : DIMENSION DE BE
C     C(I,J)   : INEGRALE SUR T CHAPEAU DU PRODUIT PI*PJ
C ----------------------------------------------------------------------
C PROGRAMMEUR :MARINA VIDRASCU    INRIA
C ---------------------------------------------------------------------
      DIMENSION  X(3),Y(3),C(6,6),AE(6)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA C/ 0.016666667,2*-0.002777778,0.,-0.01111111,0.,
     +        -0.002777778,0.01666667,-0.002777778,2*0.,-0.01111111,
     +        2*-0.002777778,0.01666667,-0.01111111,4*0.,
     +        -0.01111111,0.08888889,2*0.04444444,
     +        -0.01111111,2*0.,0.04444444,0.08888889,0.04444444,
     +        0.,-0.01111111,0.,2*0.04444444,0.08888889 /
  100 FORMAT(' ERREUR:LA TAILLE DE LA MAT. ELEM EST',
     +      I4,'AU LIEU DE',I4/)
C
C  CALCUL DU SECOND MEMBRE,INTEGRALE SURFACIQUE
C
      X21   = X(2)-X(1)
      Y21   = Y(2)-Y(1)
      X31   = X(3)-X(1)
      Y31   = Y(3)-Y(1)
      DELTA = X21*Y31-X31*Y21
C
      L = 0
      DO 1 I = 1,6
         DO 2 J  =  1,I
             L     = L+1
             AE(L) = C(I,J)*DELTA
    2    CONTINUE
    1 CONTINUE
      IF(L.EQ.LONG)RETURN
      WRITE (IMPRIM,100) LONG,L
      STOP
      END
