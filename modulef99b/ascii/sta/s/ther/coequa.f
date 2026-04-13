      SUBROUTINE COEQUA(XX,YY,AA,BB,CC,XK)
C *******************************************************************
C             SP:COEQUA
C *******************************************************************
C BUT: CALCUL DE COEFFICIENTS DE LA MATRICE DE RIGIDITE
C ,EN FORMULATION MIXTE, DES ELEMENTS QUADMQ10,QUADMQ21
C *******************************************************************
C PROGRAMMEUR DUPUY J M LAN189 JANVIER 1980
C *******************************************************************
C ......................................................................
      DOUBLE PRECISION AA,BB,CC,XK
      DIMENSION XX(*),YY(*),AA(*),BB(*),CC(*),XK(*)
C
      AA(1)=XX(1)*XX(1)*XK(1)+2*XX(1)*YY(1)*XK(2)+YY(1)*YY(1)*XK(3)
      AA(2)=2*(XX(1)*XX(3)*XK(1)+(XX(1)*YY(3)+YY(1)*XX(3))*XK(2)
     ++YY(1)*YY(3)*XK(3))
      AA(3)=XX(3)*XX(3)*XK(1)+2*XX(3)*YY(3)*XK(2)+YY(3)*YY(3)*XK(3)
C
      BB(1)=XX(1)*XX(4)*XK(1)+(XX(1)*YY(4)+YY(1)*XX(4))*XK(2)
     ++YY(1)*YY(4)*XK(3)
      BB(2)=XX(1)*XX(2)*XK(1)+(XX(1)*YY(2)+XX(2)*YY(1))*XK(2)
     ++YY(1)*YY(2)*XK(3)
      BB(3)=XX(3)*XX(4)*XK(1)+(XX(3)*YY(4)+XX(4)*YY(3))*XK(2)
     ++YY(4)*YY(3)*XK(3)
      BB(4)=XX(3)*XX(2)*XK(1)+(XX(3)*YY(2)+XX(2)*YY(3))*XK(2)
     ++YY(2)*YY(3)*XK(3)
C
      CC(1)=XX(4)*XX(4)*XK(1)+2*XX(4)*YY(4)*XK(2)+YY(4)*YY(4)*XK(3)
      CC(2)=2*(XX(4)*XX(2)*XK(1)+(XX(4)*YY(2)+XX(2)*YY(4))*XK(2)
     ++YY(4)*YY(2)*XK(3))
      CC(3)=XX(2)*XX(2)*XK(1)+2*XX(2)*YY(2)*XK(2)+YY(2)*YY(2)*XK(3)
C
      END
