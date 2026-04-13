      SUBROUTINE  RDP1DD(X,Y,N,AE,LONG)
C ***************************************
C *                                     *
C *   --------------------------------- *
C *                                     *
C ***************************************
C
C     BUT :
C    ------
C     CALCUL DES MATRICES ELEMENTAIRES POUR UN PROBLEME DE DIRICHLET
C     INTERPOLATION P1  TRIANGLE DROIT
C     VERSION DOUBLE PRECISION
C
C -------------
C LES PARAMETRES :
C --------------
C     X(I),Y(I): COORDONNEES DU  I-EME POINT
C      N       : DIMENSION DES VECTEURS X,Y  (ICI 3)
C     AE       : MATRICE ELEMENTAIRE SYMETRIQUE DONT SEULE LA PARTIE
C                TRIANGULAIRE SUPERIEURE EST STOCKEE
C     LONG     : DIMENSION DE LA MATRICE (ICI 6)
C ...................................................................
C PROGRAMMEUR : MARINA VIDRASCU   INRIA
C ...................................................................
C
       DOUBLE PRECISION  AE,X21,Y21,X31,Y31,X32,Y32,DELTA
      DIMENSION  AE(6),X(3),Y(3)
C
C CALCUL DE LA MATRICE ELEMENTAIRE SURFACIQUE
      X21=X(2)-X(1)
      Y21=Y(2)-Y(1)
      X31=X(3)-X(1)
      Y31=Y(3)-Y(1)
      X32=X(3)-X(2)
      Y32=Y(3)-Y(2)
C
      DELTA=(X21*Y31-X31*Y21)*2
C
      AE(1)=(X32*X32+Y32*Y32)/DELTA
      AE(2)=-(X31*X32+Y31*Y32)/DELTA
      AE(3)=(Y31*Y31+X31*X31)/DELTA
      AE(4)=(X21*X32+Y21*Y32)/DELTA
      AE(5)=-(X21*X31+Y21*Y31)/DELTA
      AE(6)=(X21*X21+Y21*Y21)/DELTA
C
       END
