      SUBROUTINE SDP2DD(X,Y,N,F,N1,BE,LONG)
C *******************************************
C *                                         *
C *   ------------------------------------- *
C *                                         *
C *******************************************
C
C     CALCUL DES SECONDS MEMBRES ELEMENTAIRES POUR UN PROBLEME DE
C     DIRICHLET  INTERPOLATION P2  TRIANGLE  DROIT
C     FORMULE EXACTE  SI  F EST P2
C     VERSION DOUBLE PRECISION
C
C ----------------------------------------------------------------------
C     PARAMETRES :
C     -----------
C     X(I),Y(I): COORDONNEES DU I-EME SOMMET
C     N        : DIMENSION  DE X,Y
C     F(I)     : VALEUR DU SECOND MEMBRE AU POINT I
C     N1       : DIMENSION DE F
C     BE       : SECOND MEMBRE ELEMENTAIRE
C     LONG     : DIMENSION DE BE
C ----------------------------------------------------------------------
C     PROGRAMMEUR : MARINA VIDRASCU  INRIA
C ------------------------------------------------------------------
       DOUBLE PRECISION F,BE,X21,Y21,X31,Y31,DELTA
      DIMENSION  X(3),Y(3),F(6),BE(6)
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
      BE(1)=DELTA*(F(1)/10.D0-(F(2)+F(3))/60.D0-F(5)/15.D0)
      BE(2)=DELTA*(F(2)/10.D0-(F(1)+F(3))/60.D0-F(6)/15.D0)
      BE(3)=DELTA*(F(3)/10.D0-(F(1)+F(2))/60.D0-F(4)/15.D0)
C
      BE(4)=DELTA*(8*F(4)/15.D0+4*(F(5)+F(6))/15.D0-F(3)/15.D0)
      BE(5)=DELTA*(8*F(5)/15.D0+4*(F(6)+F(4))/15.D0-F(1)/15.D0)
      BE(6)=DELTA*(8*F(6)/15.D0+4*(F(4)+F(5))/15.D0-F(2)/15.D0)
      END
