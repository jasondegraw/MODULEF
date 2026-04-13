      SUBROUTINE DOETRI(XX,YY,XK,D,A)
C ***************************************************
C BUT: CALCUL DE COEFFICIENTS CONSTANTS DE LA MATRICE
C ---  DE RIGIDITE POUR UN PROBLEME ELECTROSTATIQUE
C      EN FORMULATION MIXTE ET AXISYMETRIQUE
C ***************************************************
C PROGRAMMEUR: LE MEUR LAL 1987
C ***************************************************
      DOUBLE PRECISION  XX(*),YY(*),A(*),XK(*),D
      A(1)=(XX(1)*XX(1)*XK(1)+2*XX(1)*YY(1)*XK(2)+YY(1)*YY(1)*XK(3))/D
      A(2)=(XX(1)*XX(3)*XK(1)+(XX(1)*YY(3)+XX(3)*YY(1))*XK(2)
     *+YY(1)*YY(3)*XK(3))/D
      A(3)=(XX(3)*XX(3)*XK(1)+2*XX(3)*YY(3)*XK(2)+YY(3)*YY(3)*XK(3))/D
      END
