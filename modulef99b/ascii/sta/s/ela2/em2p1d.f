         SUBROUTINE EM2P1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                     SUR,LSUR,NDSDE,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),X21,Y21,X31,Y31,X32,Y32,
     +                 DELTA,BETA,BETA2
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,X31,Y21,Y31,X32,Y32,DELTA,
     +              NWW(1006)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NSTOC    = 1
      NMMAST   = 21*NBREMO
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
      BETA   = SUR(1) * DELTA / 24.D+00
      BETA2  = BETA * 2.D+00
C
C    -----   CALCUL DE AE(CK)  -----
C
      DO 5 J=1,21
         AE(J) = 0.D+00
    5 CONTINUE
      AE(1)  = BETA2
      AE(4)  = BETA
      AE(6)  = BETA2
      AE(11) = BETA
      AE(13) = BETA
      AE(15) = BETA2
      AE(3)  = BETA2
      AE(8)  = BETA
      AE(10) = BETA2
      AE(17) = BETA
      AE(19) = BETA
      AE(21) = BETA2
C
      END
