      SUBROUTINE TM3Q1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,Z,VOL,LVOL,AE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C  ---      HEXAEDRE Q1 DROIT
C  PARAMETRES D''ENTREE  : VOIR TM2P1D
C  --------------------
C   X,Y,Z   : TABLEAUX DES COORDONNEES DES POINTS DE L ELEMENT
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE      : MATRICE ELEMENTAIRE DE MASSE ( DIAGONALE )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C ...................................................................
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*),NOTELM(*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA(8),NZX(1012)
C
      NMMAST  =8
      NSTOC   = 0
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 1
         LVOL    = 1
         RETURN
      END IF
C
      IF ( INDICV .LE. 0 ) THEN
         IND1 =2
         IND2 =1
         IND3 =4
         IND4 =1
         IND5 =5
         IND6 =1
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(1))
         IND3 =3
         IND4 =2
         IND5 =6
         IND6 =2
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(2))
         IND1 =3
         IND2 =4
         IND5 =7
         IND6 =3
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(3))
         IND3 =4
         IND4 =1
         IND5 =8
         IND6 =4
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(4))
         IND1 =6
         IND2 =5
         IND3 =8
         IND4 =5
         IND5 =5
         IND6 =1
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(5))
         IND3 =7
         IND4 =6
         IND5 =6
         IND6 =2
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(6))
         IND1 =7
         IND2 =8
         IND5 =7
         IND6 =3
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(7))
         IND3 =8
         IND4 =5
         IND5 =8
         IND6 =4
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA(8))
         INDICV =1
      END IF
C     --   MATRICE DE MASSE ELEMENTAIRE
      DO 5 I=1,8
         AE(I) =0.0
    5 CONTINUE
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1)+X(2)+X(3)+X(4)+X(5)+X(6)+X(7)+X(8) ) / 8.
         YG = ( Y(1)+Y(2)+Y(3)+Y(4)+Y(5)+Y(6)+Y(7)+Y(8) ) / 8.
         ZG = ( Z(1)+Z(2)+Z(3)+Z(4)+Z(5)+Z(6)+Z(7)+Z(8) ) / 8.
         LONG = 1
         CALL SPUTTH('CAPA',NDSDE,XG,YG,ZG,LONG,VOL)
      END IF
      DO 6 I=1,8
         AE(I) = DELTA(I)*VOL(1)/8.
    6 CONTINUE
      END
