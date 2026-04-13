      SUBROUTINE T12SUR(X,Y,IEX1,IEX2,IMIL,POIDS,DELTA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P T12SUR
C                   ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE L ELEMENT D INTEGRATION SUR UNE ARETE
C  ---   ELEMENT COURBE P2C ET Q2C
C        VALEURS AUX 3 POINTS DE L ARETE
C  PARAMETRES D ENTREE :
C  --------------------
C     X,Y      : TABLEAU DES COORDONNEES DES POINTS DE L ELEMENT
C     IEX1 (2) : INDICE DE L EXTREMITE 1 ( RESP. 2 ) DE L ARETE
C     IMIL     : INDICE DU MILIEU DE L ARETE
C     POIDS    : POIDS DE LA FORMULE D INTEGRATION AUX 3 POINTS
C  PARAMETRE DE SORTIE :
C  -------------------
C      DELTA   : LES 3 VALEURS CONVOITEES : POINT 1 ,2 ET MILIEU
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  : PL GEORGE
C  ..................................................................
      DIMENSION X(*),Y(*),POIDS(*),DELTA(*)
      X51 = X(IMIL) - X(IEX1)
      Y51 = Y(IMIL) - Y(IEX1)
      X52 = X(IMIL) - X(IEX2)
      Y52 = Y(IMIL) - Y(IEX2)
      X21 = X(IEX2) - X(IEX1)
      Y21 = Y(IEX2) - Y(IEX1)
      DELTA(1) = SQRT( (3.*X51 + X52)*(3.*X51 + X52)
     +               + (3.*Y51 + Y52)*(3.*Y51 + Y52) ) * POIDS(1)
      DELTA(2) = SQRT( (3.*X52 + X51)*(3.*X52 + X51)
     +               + (3.*Y52 + Y51)*(3.*Y52 + Y51) ) * POIDS(2)
      DELTA(3) =  SQRT( X21*X21 + Y21*Y21)  * POIDS(3)
      END
