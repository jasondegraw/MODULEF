         SUBROUTINE EM2P2D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                     SUR,LSUR,NDSDE,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A PERRONNET  PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),X21,Y21,X31,Y31,X32,Y32,
     +                 DELTA,C60,C90,C245,C360,C445
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,X31,Y21,Y31,X32,Y32,DELTA,
     +              NWW(1006)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC    = 1
      NMMAST   = 78*NBREMO
      IF(NOCAL-1) 1,1,2
    1 NINDI    = 1
      LSUR     = NBREMO
      RETURN
    2 IF(INDICS) 3,3,4
    3 X21 = DBLE(X(2)) - DBLE(X(1))
      Y21 = DBLE(Y(2)) - DBLE(Y(1))
      X31 = DBLE(X(3)) - DBLE(X(1))
      Y31 = DBLE(Y(3)) - DBLE(Y(1))
      X32 = DBLE(X(3)) - DBLE(X(2))
      Y32 = DBLE(Y(3)) - DBLE(Y(2))
      DELTA = X21*Y31 - X31*Y21
      INDICS = 1
    4 CONTINUE
      IF ( ABS(NOTEL) .GE. 20 ) THEN
         LONG = 1
         Z    = 0.
         XX = ( X(1) + X(2) + X(3) ) / 3.
         YY = ( Y(1) + Y(2) + Y(3) ) / 3.
         CALL SPROTC(NDSDE,XX,YY,Z,LONG,LONG,SUR)
      END IF
      SUR(1) = SUR(1) * DELTA
      C60    =   SUR(1) / 60.D+00
      C90    = - SUR(1) / 90.D+00
      C245   =   SUR(1) * 2.D+00 / 45.D+00
      C360   = - SUR(1) / 360.D+00
      C445   =   2.D+00 * C245
C
C    -----   CALCUL DE AE(.)  -----
C
      DO 5 J=1,78
         AE(J) = 0.D+00
    5 CONTINUE
C   COEFFICIENTS DIAGONAUX
      K = 0
      DO 6 J=1,6
         K = K + J
         AE(K) = C60
    6 CONTINUE
      DO 7 J=7,12
         K = K + J
         AE(K) = C445
    7 CONTINUE
C   COEFFICIENTS  PRODUITS ENTRE SOMMETS
      AE( 4) = C360
      AE( 8) = C360
      AE(11) = C360
      AE(13) = C360
      AE(17) = C360
      AE(19) = C360
C   COEFFICIENTS  PRODUITS ENTRE SOMMETS ET MILIEUX
      AE(37) = C90
      AE(58) = C90
      AE(26) = C90
      AE(47) = C90
      AE(70) = C90
      AE(34) = C90
C   COEFFICIENTS  PRODUITS ENTRE  MILIEUX
      AE(43) = C245
      AE(53) = C245
      AE(62) = C245
      AE(64) = C245
      AE(74) = C245
      AE(76) = C245
      END
