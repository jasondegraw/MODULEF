      SUBROUTINE MDP1DR(X,Y,N,AE,LONG)
C *******************************************
C *                                         *
C *   ------------------------------------- *
C *                                         *
C *******************************************
C
C     CALCUL DES MATRICES ELEMENTAIRES POUR UN PROBLEME DE
C     DIRICHLET  INTERPOLATION P1  TRIANGLE  DROIT
C
C ----------------------------------------------------------------------
C     X(I),Y(I): COORDONNEES DU I-EME SOMMET
C     N        : DIMENSION  DE X,Y
C     AE       : MATRICE ELEMENTAIRE
C     LONG     : DIMENSION DE BE
C ----------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU   INRIA
C ---------------------------------------------------------------------
      DIMENSION  X(3),Y(3),AE(6)
C
C  CALCUL DU SECOND MEMBRE,INTEGRALE SURFACIQUE
C
      X21=X(2)-X(1)
      Y21=Y(2)-Y(1)
      X31=X(3)-X(1)
      Y31=Y(3)-Y(1)
C
      DELTA=(X21*Y31-X31*Y21)/6.D0
C
      DO 1 I=1,6
           AE(I)=0.D0
    1 CONTINUE
       DO 2 I=1,3
       AE(I*(I+1)/2)=DELTA
    2  CONTINUE
      END
