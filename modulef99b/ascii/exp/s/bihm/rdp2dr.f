      SUBROUTINE  RDP2DR(X,Y,N,AE,LONG)
C ***************************************
C *                                     *
C *   --------------------------------- *
C *                                     *
C ***************************************
C
C     CALCUL DES MATRICES ELEMENTAIRES POUR UN PROBLEME DE DIRICHLET
C     INTERPOLATION P2  TRIANGLE DROIT
C
C -------------
C  LES PARAMETRES :
C  --------------
C     X(I),Y(I)  : COORDONNEES DU  I-EME POINT
C      N         : DIMENSION DES VECTEURS X,Y  (ICI 3)
C     AE         : MATRICE ELEMENTAIRE SYMETRIQUE DONT SEULE LA PARTIE
C                  TRIANGULAIRE SUPERIEURE EST STOCKEE
C     LONG       : DIMENSION DE LA MATRICE (ICI 21)
C     C(I,J,L,K) : INTEGRALE SUR T CHADEAU DU PRODUIT(DERIVEE J-EME
C                  DE PI)*(DERIVEE K-EME DE  PL)  (PI SONT LES
C                  FONCTIONS DE BASE SUR T CHAPEAU
C
C ---------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU   INRIA
C ---------------------------------------------------------------------
      DIMENSION  C(6,2,6,2) ,AE(21),X(3),Y(3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      DATA C/0.5,0.1666667,0.,-0.6666667,2*0.,0.5,0.,0.1666667,2*0.,
     +     -0.6666667,0.1666667,0.5,0.,-0.6666667,2*0.,0.1666667,0.,
     +     -0.1666667,-0.6666667,0.6666667,13*0.,2*-0.6666667,0.,
     +     1.333333,2*0.,-0.6666667,2*0.,0.6666667,-0.6666667,0.6666667,
     +     4*0.,1.333333,-1.333333,2*0.,0.6666667,-0.6666667,0.6666667,
     +     -0.6666667,4*0.,-1.333333,1.333333,2*0.,-0.6666667,0.6666667,
     +     -0.6666667,0.6666667,0.5,0.1666667,0.,-0.6666667,2*0.,0.5,0.,
     +     0.1666667,2*0.,-0.6666667,12*0.,0.1666667,-0.1666667,2*0.,
     +     0.6666667,-0.6666667,0.1666667,0.,0.5,2*0.,-0.6666667,0.,
     +     -.6666667,0.,0.6666667,-0.6666667,0.6666667,3*0.,1.333333,
     +     -1.333333,2*0.,0.6666667,0.,-0.6666667,0.6666667,-0.6666667,
     +     3*0.,-1.333333,
     +     1.333333,0.,-0.6666667,2*0.,0.6666667,-0.6666667,0.6666667,
     +     -0.6666667,0.,-0.6666667,2*0.,1.333333/
  100 FORMAT(' ERREUR:LA TAILLE DE LA MATRICE ELEMENTAIRE EST',I4,
     +      'AU LIEU DE',I4/)
C
C CALCUL DE LA MATRICE ELEMENTAIRE SURFACIQUE
      X21=X(2)-X(1)
      Y21=Y(2)-Y(1)
      X31=X(3)-X(1)
      Y31=Y(3)-Y(1)
C
      DELTA=X21*Y31-X31*Y21
      DEL11=(X31*X31+Y31*Y31)/DELTA
      DEL22=(X21*X21+Y21*Y21)/DELTA
      DEL12=-(X31*X21+Y31*Y21)/DELTA
C
      L=0
      DO 1  J=1,6
      DO 1  I=1,J
C
               L=L+1
               AE(L)=DEL11*C(I,1,J,1)+DEL12*(C(I,1,J,2)+C(I,2,J,1))+
     +               DEL22*C(I,2,J,2)
C
    1 CONTINUE
      IF(L.EQ.LONG) RETURN
      WRITE (IMPRIM,100) LONG,L
      STOP
      END
