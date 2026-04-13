      SUBROUTINE E33INV(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DFINV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               S.P E33INV
C               ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  :  CALCUL DE L INVERSE D UNE MATRICE 3*3 DONT LES ELEMENTS
C  ---     SONT DES DIFFERENCES DE COORDONNEES
C          (AU DETERMINANT PRES)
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
C  DFINV   :TABLEAU 3*3 DE L INVERSE (AU DETERMINANT PRES)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE . INRIA FEVRIER 1981
C  ....................................................................
C  .....................................................................
      DOUBLE PRECISION X12,X34,X56,Y12,Y34,Y56,Z12,Z34,Z56,DFINV
      DIMENSION X(*),Y(*),Z(*),DFINV(3,*)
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
C  CALCUL DE L INVERSE
C
      DFINV(1,1) =  Y34*Z56-Y56*Z34
      DFINV(1,2) =  Y56*Z12-Y12*Z56
      DFINV(1,3) =  Y12*Z34-Y34*Z12
      DFINV(2,1) =  X56*Z34-X34*Z56
      DFINV(2,2) =  X12*Z56-X56*Z12
      DFINV(2,3) =  X34*Z12-X12*Z34
      DFINV(3,1) =  X34*Y56-X56*Y34
      DFINV(3,2) =  X56*Y12-X12*Y56
      DFINV(3,3) =  X12*Y34-X34*Y12
      END
