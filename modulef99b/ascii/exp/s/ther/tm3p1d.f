      SUBROUTINE TM3P1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,Z,VOL,LVOL,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C  ---      TETRAEDRE P1 DROIT
C  PARAMETRES D''ENTREE  :  VOIR TM2P1D
C  --------------------
C  PARAMETRE DE SORTIE  :
C  --------------------
C   AE      : MATRICE ELEMENTAIRE DE MASSE ( DIAGONALE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA MARS 1981
C  ...................................................................
      DIMENSION AE(*),X(*),Y(*),Z(*),VOL(*),NOTELM(*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA,NZX(1019)
C
      NMMAST  = 4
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
         IND3 =3
         IND4 =1
         IND5 =4
         IND6 =1
         CALL T23DEL(X,Y,Z,IND1,IND2,IND3,IND4,IND5,IND6,DELTA)
         INDICV =1
      END IF
C
      DO 5 I=1,4
         AE(I) =0.0
    5 CONTINUE
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         ZG = ( Z(1) + Z(2) + Z(3) + Z(4) ) / 4.
         LONG = 1
         CALL SPUTTH('CAPA',NDSDE,XG,YG,ZG,LONG,VOL)
      END IF
      DO 6 I=1,4
         AE(I) = DELTA*VOL(1)/24.
    6 CONTINUE
      END
