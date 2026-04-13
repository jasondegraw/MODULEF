      SUBROUTINE COETET(XK,XX,YY,ZZ,D,A)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       SP :COETET
C                       ---------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C -----
C CALCUL DE COEFFICIENTS DEPENDANTS DES COORDONNEES DU TETRAEDRE
C COURANT NECESSAIRES AU CALCUL DE LA MATRICE DE RIGIDITE DES
C ELEMENTS MIXTES THERMIQUES TRIDIMENSIONNELS TETR M3T1,TETR M3T2
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAB: LAN189,PARIS,JANVIER 1981
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ......................................................................
C .....................................................................
      DOUBLE PRECISION XK,A
      DIMENSION XK(*),XX(*),YY(*),ZZ(*),A(*)
C
      A(1)=(XK(1)*XX(1)*XX(1)+XK(3)*YY(1)*YY(1)+XK(6)*ZZ(1)*ZZ(1)
     ++2*(XK(2)*XX(1)*YY(1)+XK(4)*XX(1)*ZZ(1)+XK(5)*YY(1)*ZZ(1)))/D
C
      A(2)=(XK(1)*XX(2)*XX(2)+XK(3)*YY(2)*YY(2)+XK(6)*ZZ(2)*ZZ(2)
     ++2*(XK(2)*XX(2)*YY(2)+XK(4)*XX(2)*ZZ(2)+XK(5)*YY(2)*ZZ(2)))/D
C
      A(3)=(XK(1)*XX(3)*XX(3)+XK(3)*YY(3)*YY(3)+XK(6)*ZZ(3)*ZZ(3)
     ++2*(XK(2)*XX(3)*YY(3)+XK(4)*XX(3)*ZZ(3)+XK(5)*YY(3)*ZZ(3)))/D
C
      A(4)=(XK(1)*XX(1)*XX(2)+XK(3)*YY(1)*YY(2)+XK(6)*ZZ(1)*ZZ(2)
     ++XK(2)*(XX(2)*YY(1)+XX(1)*YY(2))+XK(4)*(XX(2)*ZZ(1)+XX(1)*ZZ(2))
     ++XK(5)*(ZZ(1)*YY(2)+ZZ(2)*YY(1)))/D
C
      A(5)=(XK(1)*XX(1)*XX(3)+XK(3)*YY(1)*YY(3)+XK(6)*ZZ(1)*ZZ(3)
     ++XK(2)*(XX(3)*YY(1)+XX(1)*YY(3))+XK(4)*(XX(3)*ZZ(1)+XX(1)*ZZ(3))
     ++XK(5)*(ZZ(1)*YY(3)+ZZ(3)*YY(1)))/D
C
      A(6)=(XK(1)*XX(3)*XX(2)+XK(3)*YY(3)*YY(2)+XK(6)*ZZ(3)*ZZ(2)
     ++XK(2)*(XX(2)*YY(3)+XX(3)*YY(2))+XK(4)*(XX(2)*ZZ(3)+XX(3)*ZZ(2))
     ++XK(5)*(ZZ(3)*YY(2)+ZZ(2)*YY(3)))/D
C
      END
