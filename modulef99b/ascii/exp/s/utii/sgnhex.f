      SUBROUTINE SGNHEX(X,Y,Z,DD,SENS)
C **********************************************************************
C                       SP:SGNHEX
C **********************************************************************
C BUT :
C ******
C CALCULE LE SENS DES ARETES D UN HEXAEDRE
C **********************************************************************
C PARAMETRES D ENTREE:
C --------------------
C X : TABLEAU DES ABSCISSES DES POINTS DE L ELEMENT
C Y : TABLEAU DES ORDONNEES DES POINTS DE L ELEMENT
C Z : TABLEAU DES COTES DES POINTS DE L ELEMENT
C              -----------------------
C PARAMETRE DE SORTIE :
C ---------------------
C SENS : TABLEAU DU SENS DES FACES
C *******************************************************************
C PROGRAMMEUR: DUPUY J M,LAB:LAN189,PARIS,JANVIER 1981
C **********************************************************************
C ......................................................................
      DIMENSION X(*),Y(*),Z(*),DD(*),SENS(*)
C
      I=0
C
      DD(1)=X(3)-X(1)
      DD(2)=Y(3)-Y(1)
      DD(3)=Z(3)-Z(1)
C
      DD(4)=X(4)-X(2)
      DD(5)=Y(4)-Y(2)
      DD(6)=Z(4)-Z(2)
C
    8 DD(7)=DD(3)*DD(4)-DD(1)*DD(6)
      DD(8)=DD(1)*DD(5)-DD(2)*DD(4)
      DD(9)=DD(2)*DD(6)-DD(5)*DD(3)
      I=I+1
C
      SENS(I)=ISIGNO(DD(7),DD(8),DD(9))
      GOTO(2,3,4,5,6,7),I
    2 DD(1)=X(8)-X(1)
      DD(2)=Y(8)-Y(1)
      DD(3)=Z(8)-Z(1)
C
      DD(4)=X(5)-X(4)
      DD(5)=Y(5)-Y(4)
      DD(6)=Z(5)-Z(4)
      GOTO8
C
    3 DD(1)=X(6)-X(1)
      DD(2)=Y(6)-Y(1)
      DD(3)=Z(6)-Z(1)
C
      DD(4)=X(2)-X(5)
      DD(5)=Y(2)-Y(5)
      DD(6)=Z(2)-Z(5)
      GOTO8
C
    4 DD(1)=X(7)-X(5)
      DD(2)=Y(7)-Y(5)
      DD(3)=Z(7)-Z(5)
C
      DD(4)=X(6)-X(8)
      DD(5)=Y(6)-Y(8)
      DD(6)=Z(6)-Z(8)
      GOTO8
C
    5 DD(1)=X(7)-X(2)
      DD(2)=Y(7)-Y(2)
      DD(3)=Z(7)-Z(2)
C
      DD(4)=X(3)-X(6)
      DD(5)=Y(3)-Y(6)
      DD(6)=Z(3)-Z(6)
      GOTO8
C
    6 DD(1)=X(7)-X(4)
      DD(2)=Y(7)-Y(4)
      DD(3)=Z(7)-Z(4)
C
      DD(4)=X(8)-X(3)
      DD(5)=Y(8)-Y(3)
      DD(6)=Z(8)-Z(3)
C
      GOTO8
    7 RETURN
      END
