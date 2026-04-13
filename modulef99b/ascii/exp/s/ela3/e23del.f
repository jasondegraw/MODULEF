      SUBROUTINE E23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               S.P E23DEL
C               ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CALCUL DU DETERMINANT D UNE MATRICE 3*3 DONT LES AIJ SONT DES
C  ---    DIFFERENCES DE COORDONNEES
C
C  PARAMETRES D ENTREE  :
C  ---------------------
C   X         :TABLEAU DES ABCISSES DES POINTS
C   Y         :TABLEAU DES ORDONNEES DES POINTS
C   Z         :TABLEAU DES COTES DES POINTS
C   IND1,IND2 :INDICES POUR LA LIGNE 1
C   IND3,IND4 :INDICES POUR LA LIGNE 2
C   IND5,IND6 :INDICES POUR LA LIGNE 3
C
C  PARAMETRE DE SORTIE :  EN DOUBLE PRECISION
C  ---------------------
C  DELT   : LE DETERMINANT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE . INRIA FEVRIER 1981
C  ....................................................................
C  .....................................................................
      DOUBLE PRECISION X12,X34,X56,Y12,Y34,Y56,Z12,Z34,Z56,DELT
      DIMENSION X(*),Y(*),Z(*)
C
      I2 =IND2
      I1 =IND1
      X12 =X(I1)-X(I2)
      Y12 =Y(I1)-Y(I2)
      Z12 =Z(I1)-Z(I2)
      I2 =IND4
      I1 =IND3
      X34 =X(I1)-X(I2)
      Y34 =Y(I1)-Y(I2)
      Z34 =Z(I1)-Z(I2)
      I2 =IND6
      I1 =IND5
      X56 =X(I1)-X(I2)
      Y56 =Y(I1)-Y(I2)
      Z56 =Z(I1)-Z(I2)
C
C  CALCUL DU DETERMINANT
C
      DELT =X56*(Y12*Z34-Y34*Z12)
     +      +Y56*(X34*Z12-X12*Z34)
     +      +Z56*(X12*Y34-X34*Y12)
      END
