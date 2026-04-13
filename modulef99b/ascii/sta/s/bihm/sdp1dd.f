      SUBROUTINE SDP1DD(X,Y,N,F,N1,BE,LONG)
C *******************************************
C *                                         *
C *   ------------------------------------- *
C *                                         *
C *******************************************
C
C     CALCUL DES SECONDS MEMBRES ELEMENTAIRES POUR UN PROBLEME DE
C     DIRICHLET  INTERPOLATION P1  TRIANGLE  DROIT
C
C ----------------------------------------------------------------------
C     X(I),Y(I): COORDONNEES DU I-EME SOMMET
C     N        : DIMENSION  DE X,Y
C     F(I)     : VALEUR DU SECOND MEMBRE AU POINT I
C     N1       : DIMENSION DE F
C     BE       : SECOND MEMBRE ELEMENTAIRE
C     LONG     : DIMENSION DE BE
C ----------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU INRIA
C ---------------------------------------------------------------------
       DOUBLE PRECISION F,BE,X21,Y21,X31,Y31,DELTA
      DIMENSION  X(3),Y(3),F(3),BE(3)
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
      DO 1 I=1,3
           BE(I)=F(I)*DELTA
    1 CONTINUE
      END
