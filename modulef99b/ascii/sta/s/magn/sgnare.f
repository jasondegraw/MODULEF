      SUBROUTINE SGNARE(X,Y,Z,XX,YY,ZZ,SENS)
C **************************************************
C BUT :
C -----
C CALCUL DU SENS DE CHAQUE ARETE D UN TETRAEDRE
C **************************************************
C PARAMETRES D ENTREE:
C --------------------
C X : TABLEAU DES ABSCISSES DES POINTS DE L ELEMENT
C Y : TABLEAU DES ORDONNEES DES POINTS DE L ELEMENT
C Z : TABLEAU DES COTES DES POINTS DE L ELEMENT
C
C PARAMETRE DE SORTIE :
C ---------------------
C SENS : TABLEAU DU SENS DES ARETES
C **************************************************
C  PROGRAMMEUR : TOUZE         L.A.L. ORSAY
C  .................................................
      REAL X(*),Y(*),Z(*),XX(*),YY(*),ZZ(*),SENS(*)
      INTEGER ISIGNO
C
        XX(1) = X(2)-X(1)
        YY(1) = Y(2)-Y(1)
        ZZ(1) = Z(2)-Z(1)
      SENS(1) = ISIGNO(XX(1),YY(1),ZZ(1))
C
        XX(2) = X(3)-X(2)
        YY(2) = Y(3)-Y(2)
        ZZ(2) = Z(3)-Z(2)
      SENS(2) = ISIGNO(XX(2),YY(2),ZZ(2))
C
        XX(3) = X(1)-X(3)
        YY(3) = Y(1)-Y(3)
        ZZ(3) = Z(1)-Z(3)
      SENS(3) = ISIGNO(XX(3),YY(3),ZZ(3))
C
        XX(4) = X(4)-X(1)
        YY(4) = Y(4)-Y(1)
        ZZ(4) = Z(4)-Z(1)
      SENS(4) = ISIGNO(XX(4),YY(4),ZZ(4))
C
        XX(5) = X(4)-X(2)
        YY(5) = Y(4)-Y(2)
        ZZ(5) = Z(4)-Z(2)
      SENS(5) = ISIGNO(XX(5),YY(5),ZZ(5))
C
        XX(6) = X(4)-X(3)
        YY(6) = Y(4)-Y(3)
        ZZ(6) = Z(4)-Z(3)
      SENS(6) = ISIGNO(XX(6),YY(6),ZZ(6))
      RETURN
      END
