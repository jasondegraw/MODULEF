      SUBROUTINE SGNQUA(X,Y,XX,YY,SENS)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU SENS DE CHAQUE ARETE D UN QUADRANGLE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE:
C -------------------
C X : TABLEAU DES ABSCISSES DES POINTS DE L ELEMENT
C Y : TABLEAU DES ORDONNEES DES POINTS DE L ELEMENT
C PARAMETRE DE SORTIE :
C --------------------
C SENS : TABLEAU DU SENS DES ARETES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR DUPUY J M LAN189 PARIS JANVIER 1980
C ...................................................................
      DIMENSION X(*),Y(*),XX(*),YY(*),SENS(*)
      ZZ = 0.
      DO 1 I=1,4
         K = I + 1
         IF ( K .GE. 5 ) K = 1
         XX(I) = X(K) - X(I)
         YY(I) = Y(K) - Y(I)
         SENS(I) = ISIGNO(XX(I),YY(I),ZZ)
    1 CONTINUE
      END
