      SUBROUTINE COETRI(XX,YY,XK,D,A)
C **********************************************************************
C                      SP:COETRI
C **********************************************************************
C    BUT:
C ************
C CALCUL DE COEFFICIENTS CONSTANTS DE LA MATRICE DE RIGIDITE
C DES ELEMENTS THERMIQUES MIXTES TRIA MT10,TRIA MT21
C **********************************************************************
C PROGRAMMEUR: DUPUY J M LAN189 PARIS JANVIER 1980
C **********************************************************************
C ......................................................................
      DOUBLE PRECISION A,XK
      DIMENSION XX(*),YY(*),A(*),XK(*)
      A(1)=(XX(1)*XX(1)*XK(1)+2*XX(1)*YY(1)*XK(2)+YY(1)*YY(1)*XK(3))/D
      A(2)=(XX(1)*XX(3)*XK(1)+(XX(1)*YY(3)+XX(3)*YY(1))*XK(2)
     ++YY(1)*YY(3)*XK(3))/D
      A(3)=(XX(3)*XX(3)*XK(1)+2*XX(3)*YY(3)*XK(2)+YY(3)*YY(3)*XK(3))/D
      END
