      SUBROUTINE E13SUR(X,Y,Z,IND1,IND2,IND3,IND4,NFACE,DELT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C               S.P E13SUR
C               ---------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  :  CALCUL DE L ELEMENT D INTEGRATION POUR LES FACES .
C  ----     POUR L HEXAEDRE : FACES RECTANGULAIRES
C           POUR LE TETRAEDRE : FACES TRIANGULAIRES
C           POUR LE PENTAEDRE : LES 2 TYPES DE FACES
C
C  PARAMETRES D ENTREE  :
C  ---------------------
C  X        : TABLEAU DES ABCISSES DES POINTS
C  Y        : TABLEAU DES ORDONNEES DES POINTS
C  Z        : TABLEAU DES COTES DES POINTS
C  IND1     : NUMERO DU PREMIER POINT
C  IND2     : NUMERO DU SECOND POINT
C  IND3     : NUMERO DU TROISIEME POINT
C  IND4     : NUMERO DU QUATRIEME POINT (SELON NFACE)
C  NFACE    : 3 SI LA FACE EST TRIANGULAIRE , 4 SINON
C
C  PARAMETRE DE SORTIE  :  EN DOUBLE PRECISION
C  --------------------
C  DELT     : TABLEAU DU RESULTAT AUX 3 (4) POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE . INRIA FEVRIER 1981 .
C  .....................................................................
      DOUBLE PRECISION X21,X31,X32,X34,X41,Y21,Y31,Y32,Y34,Y41
     +                 Z21,Z31,Z32,Z34,Z41, XY, XZ, YZ,DELTA,DELT
      DIMENSION X(*),Y(*),Z(*),DELT(*)
C
      IF (NFACE.EQ.4) GO TO 1
      IF (NFACE.NE.3) STOP
C
C   FACES TRIANGULAIRES
C
      X21  =X(IND2)-X(IND1)
      X31  =X(IND3)-X(IND1)
      Y21  =Y(IND2)-Y(IND1)
      Y31  =Y(IND3)-Y(IND1)
      Z21  =Z(IND2)-Z(IND1)
      Z31  =Z(IND3)-Z(IND1)
      XY =X21*Y31-X31*Y21
      XZ =X21*Z31-X31*Z21
      YZ =Y21*Z31-Y31*Z21
      DELTA = XY*XY + XZ*XZ + YZ*YZ
      DELTA =DSQRT(DELTA)
      DELT(1) =DELTA
      DELT(2) =DELTA
      DELT(3) =DELTA
      RETURN
C
C  FACES RECTANGULAIRES
C
    1 CONTINUE
      X21  =X(IND2)-X(IND1)
      X32  =X(IND3)-X(IND2)
      X34  =X(IND3)-X(IND4)
      X41  =X(IND4)-X(IND1)
      Y21  =Y(IND2)-Y(IND1)
      Y32  =Y(IND3)-Y(IND2)
      Y34  =Y(IND3)-Y(IND4)
      Y41  =Y(IND4)-Y(IND1)
      Z21  =Z(IND2)-Z(IND1)
      Z32  =Z(IND3)-Z(IND2)
      Z34  =Z(IND3)-Z(IND4)
      Z41  =Z(IND4)-Z(IND1)
C
      XY = X21*Y41-X41*Y21
      XZ = X21*Z41-X41*Z21
      YZ = Y21*Z41-Y41*Z21
      DELTA = XY*XY + XZ*XZ + YZ*YZ
      DELTA = DSQRT(DELTA)
      DELT(1) = DELTA
C
      XY = X21*Y32-X32*Y21
      XZ = X21*Z32-X32*Z21
      YZ = Y21*Z32-Y32*Z21
      DELTA = XY*XY + XZ*XZ + YZ*YZ
      DELTA = DSQRT(DELTA)
      DELT(2) = DELTA
C
      XY = X34*Y32-X32*Y34
      XZ = X34*Z32-X32*Z34
      YZ = Y34*Z32-Y32*Z34
      DELTA = XY*XY + XZ*XZ + YZ*YZ
      DELTA = DSQRT(DELTA)
      DELT(3) = DELTA
C
      XY = X34*Y41-X41*Y34
      XZ = X34*Z41-X41*Z34
      YZ = Y41*Z34-Y34*Z41
      DELTA = XY*XY + XZ*XZ + YZ*YZ
      DELTA = DSQRT(DELTA)
      DELT(4) = DELTA
      END
