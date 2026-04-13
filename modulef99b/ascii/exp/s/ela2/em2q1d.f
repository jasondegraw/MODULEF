      SUBROUTINE EM2Q1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,NDSDE,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE MASSE
C    ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN QUADRANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),BETA4,X21,Y21,X31,Y31,X32,Y32,
     +                 X41,Y41,X43,Y43,X42,Y42,DELT1,DELT2,DELT3,DELT4
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,X41,Y41,
     +              X42,Y42,X43,Y43,DELT1,DELT2,DELT3,DELT4,NWW(988)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NSTOC   = 0
      NMMAST  = 8*NBREMO
      IF(NOCAL-1) 1,1,2
    1 NINDI   = 1
      LSUR    = NBREMO
      RETURN
    2 IF(INDICS) 3,3,4
    3 X21  = DBLE(X(2)) - DBLE(X(1))
      Y21  = DBLE(Y(2)) - DBLE(Y(1))
      X31  = DBLE(X(3)) - DBLE(X(1))
      Y31  = DBLE(Y(3)) - DBLE(Y(1))
      X32  = DBLE(X(3)) - DBLE(X(2))
      Y32  = DBLE(Y(3)) - DBLE(Y(2))
      X41  = DBLE(X(4)) - DBLE(X(1))
      Y41  = DBLE(Y(4)) - DBLE(Y(1))
      X42  = DBLE(X(4)) - DBLE(X(2))
      Y42  = DBLE(Y(4)) - DBLE(Y(2))
      X43  = DBLE(X(4)) - DBLE(X(3))
      Y43  = DBLE(Y(4)) - DBLE(Y(3))
      DELT1  = X21*Y41 - X41*Y21
      DELT2  = X21*Y32 - X32*Y21
      DELT3  = X32*Y43 - X43*Y32
      DELT4  = X41*Y43 - X43*Y41
      INDICS  = 1
C
    4 DO 5 I=1,8
    5    AE(I) = 0.D+00
      IF ( ABS(NOTEL) .GE. 20 ) THEN
         LONG = 1
         Z    = 0.
         XX = ( X(1) + X(2) + X(3) ) / 3.
         YY = ( Y(1) + Y(2) + Y(3) ) / 3.
         CALL SPROTC(NDSDE,XX,YY,Z,LONG,LONG,SUR)
      END IF
      BETA4 = SUR(1) / 4.D+00
C
      AE(1)  = DELT1 * BETA4
      AE(3)  = DELT2 * BETA4
      AE(5) = DELT3 * BETA4
      AE(7) = DELT4 * BETA4
      AE(2)  = DELT1 * BETA4
      AE(4) = DELT2 * BETA4
      AE(6) = DELT3 * BETA4
      AE(8) = DELT4 * BETA4
      END
