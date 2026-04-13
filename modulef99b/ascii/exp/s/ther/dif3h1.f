      SUBROUTINE DIF3H1(X,Y,Z,XX,YY,ZZ)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C             SP: DIF3H1
C             ---------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCUL DE COEFFICIENTS DEPENDANTS DES COORDONNEES DES
C POINTS DE L HEXAEDRE COURANT POUR LES ELEMENTS MIXTES THERMIQUES
C HEXA M3H1,HEXA M3H2
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M ,LAB:LAN189,PARIS,JANVIER 81
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ......................................................................
      DIMENSION X(*),Y(*),Z(*),XX(*),YY(*),ZZ(*)
C
      XX(1)=X(2)-X(1)
      XX(2)=X(3)-X(4)
      XX(3)=X(7)-X(8)
      XX(4)=X(6)-X(5)
C
      YY(1)=Y(2)-Y(1)
      YY(2)=Y(3)-Y(4)
      YY(3)=Y(7)-Y(8)
      YY(4)=Y(6)-Y(5)
C
      ZZ(1)=Z(2)-Z(1)
      ZZ(2)=Z(3)-Z(4)
      ZZ(3)=Z(7)-Z(8)
      ZZ(4)=Z(6)-Z(5)
C
      XX(5)=X(4)-X(1)
      XX(6)=X(3)-X(2)
      XX(7)=X(7)-X(6)
      XX(8)=X(8)-X(5)
C
      YY(5)=Y(4)-Y(1)
      YY(6)=Y(3)-Y(2)
      YY(7)=Y(7)-Y(6)
      YY(8)=Y(8)-Y(5)
C
      ZZ(5)=Z(4)-Z(1)
      ZZ(6)=Z(3)-Z(2)
      ZZ(7)=Z(7)-Z(6)
      ZZ(8)=Z(8)-Z(5)
C
      XX(9)=X(5)-X(1)
      XX(10)=X(6)-X(2)
      XX(11)=X(7)-X(3)
      XX(12)=X(8)-X(4)
C
      YY(9)=Y(5)-Y(1)
      YY(10)=Y(6)-Y(2)
      YY(11)=Y(7)-Y(3)
      YY(12)=Y(8)-Y(4)
C
      ZZ(9)=Z(5)-Z(1)
      ZZ(10)=Z(6)-Z(2)
      ZZ(11)=Z(7)-Z(3)
      ZZ(12)=Z(8)-Z(4)
      END
