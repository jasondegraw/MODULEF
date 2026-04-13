      SUBROUTINE ER2Q1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,NDSDE,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C    ---   INTERPOLATION LAGRANGE DEGRE 1 SUR UN QUADRANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE  . INRIA .
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),E,ES,E1,E2,E3,E4,E5,E6,
     +                 X21,Y21,X31,Y31,X32,Y32,X41,Y41,X43,Y43,X42,Y42,
     +                 X42C,Y42C,X41C,Y41C,X21C,Y21C,
     +                 X32C,Y32C,X31C,Y31C,X43C,Y43C,
     +                 DELT1,DELT2,DELT3,DELT4,DEL1,DEL2,DEL3,DEL4
      DIMENSION NOTEL(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,X21,Y21,X31,Y31,X32,Y32,X41,
     +              Y41,X42,Y42,X43,Y43,DELT1,DELT2,DELT3,DELT4,ES(6),
     +              E(6),NWWW(964)
      EQUIVALENCE (E(1),E1),(E(2),E2),(E(3),E3),(E(4),E4),(E(5),E5),
     +            (E(6),E6)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NSTOC   = 1
      NMMAST  = 36*NBREMO
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 1
      LSUR = 6*NBREMO
      RETURN
    2 IF(INDICS) 3,3,4
    3 X21  = DBLE(X(2)) - DBLE(X(1))
      Y21  = DBLE(Y(2)) - DBLE(Y(1))
      X31  = DBLE(X(3)) - DBLE(X(1))
      Y31  = DBLE(Y(3)) - DBLE(Y(1))
      X42  = DBLE(X(4)) - DBLE(X(2))
      Y42  = DBLE(Y(4)) - DBLE(Y(2))
      X32  = DBLE(X(3)) - DBLE(X(2))
      Y32  = DBLE(Y(3)) - DBLE(Y(2))
      X43  = DBLE(X(4)) - DBLE(X(3))
      Y43  = DBLE(Y(4)) - DBLE(Y(3))
      X41  = DBLE(X(4)) - DBLE(X(1))
      Y41  = DBLE(Y(4)) - DBLE(Y(1))
C
      DELT1  = X21*Y41 - X41*Y21
      DELT2  = X21*Y32 - X32*Y21
      DELT3  = X32*Y43 - X43*Y32
      DELT4  = X41*Y43 - X43*Y41
      INDICS  = 1
    4 CONTINUE
      IF (INDICE) 5,5,10
    5 CONTINUE
      LOPT = NOTEL(1)
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XX =  ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YY =  ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTEL(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SUR)
         LOPT = NOTEL(1) - 20
      END IF
      CALL E72ELA(LOPT,SUR,E)
      INDICE = 1
      CALL TRTATA(E,ES,6*NBREMO)
   10 CONTINUE
C
         Y42C  = Y42*Y42
         X42C  = X42*X42
         Y41C  = Y41*Y41
         X41C  = X41*X41
         Y21C  = Y21*Y21
         X21C  = X21*X21
         Y32C  = Y32*Y32
         X32C  = X32*X32
         Y31C  = Y31*Y31
         X31C  = X31*X31
         Y43C  = Y43*Y43
         X43C  = X43*X43
         DEL1  = .25D+00 / DELT1
         DEL2  = .25D+00 / DELT2
         DEL3  = .25D+00 / DELT3
         DEL4  = .25D+00 / DELT4
C
      AE(1) =  (E1*Y42C + E6*X42C - 2.D00*E4*X42*Y42) * DEL1
     +       + (E1*Y43C + E6*X43C - 2.D00*E4*X43*Y43) * DEL4
     +       + (E1*Y32C + E6*X32C - 2.D00*E4*X32*Y32) * DEL2
      AE(4) =- (E1*Y42*Y41 + E6*X41*X42 - E4*(X41*Y42+X42*Y41)) * DEL1
     +       - (E1*Y31*Y32 + E6*X31*X32 - E4*(X31*Y32+X32*Y31)) * DEL2
      AE(6) =  (E1*Y41C + E6*X41C - 2.D00*E4*X41*Y41) * DEL1
     +       + (E1*Y31C + E6*X31C - 2.D00*E4*X31*Y31) * DEL2
     +       + (E1*Y43C + E6*X43C - 2.D00*E4*X43*Y43) * DEL3
      AE(11)=  (E1*Y21*Y32 + E6*X21*X32 - E4*(X21*Y32+X32*Y21)) * DEL2
     +       - (E1*Y41*Y43 + E6*X41*X43 - E4*(X41*Y43+X43*Y41)) * DEL4
      AE(13)=- (E1*Y21*Y31 + E6*X21*X31 - E4*(X21*Y31+X31*Y21)) * DEL2
     +       - (E1*Y42*Y43 + E6*X43*X42 - E4*(X42*Y43+X43*Y42)) * DEL3
      AE(15)=  (E1*Y21C + E6*X21C - 2.D00*E4*X21*Y21) * DEL2
     +       + (E1*Y42C + E6*X42C - 2.D00*E4*X42*Y42) * DEL3
     +       + (E1*Y41C + E6*X41C - 2.D00*E4*X41*Y41) * DEL4
      AE(22)=  (E1*Y42*Y21 + E6*X42*X21 - E4*(X21*Y42+X42*Y21)) * DEL1
     +       + (E1*Y31*Y43 + E6*X31*X43 - E4*(X31*Y43+X43*Y31)) * DEL4
      AE(24)=- (E1*Y41*Y21 + E6*X41*X21 - E4*(X21*Y41+X41*Y21)) * DEL1
     +       + (E1*Y32*Y43 + E6*X32*X43 - E4*(X32*Y43+X43*Y32)) * DEL3
      AE(26)=- (E1*Y32*Y42 + E6*X32*X42 - E4*(X32*Y42+X42*Y32)) * DEL3
     +       - (E1*Y31*Y41 + E6*X31*X41 - E4*(X31*Y41+X41*Y31)) * DEL4
      AE(28)=  (E1*Y21C + E6*X21C - 2.D00*E4*X21*Y21) * DEL1
     +       + (E1*Y32C + E6*X32C - 2.D00*E4*X32*Y32) * DEL3
     +       + (E1*Y31C + E6*X31C - 2.D00*E4*X31*Y31) * DEL4
      AE(2) =- ((E2+E6)*X42*Y42 - E4*Y42C - E5*X42C) * DEL1
     +       - ((E2+E6)*X32*Y32 - E4*Y32C - E5*X32C) * DEL2
     +       - ((E2+E6)*Y43*X43 - E4*Y43C - E5*X43C) * DEL4
      AE(5) =  (E2*X42*Y41 + E6*Y42*X41 - E4*Y42*Y41 - E5*X42*X41)*DEL1
     +       + (E2*X32*Y31 + E6*Y32*X31 - E4*Y32*Y31 - E5*X32*X31)*DEL2
      AE(12)=- (E2*X32*Y21 + E6*X21*Y32 - E4*Y32*Y21 - E5*X32*X21)*DEL2
     +       + (E2*X43*Y41 + E6*Y43*X41 - E4*Y43*Y41 - E5*X43*X41)*DEL4
      AE(23)=- (E2*X42*Y21 + E6*Y42*X21 - E4*Y42*Y21 - E5*X42*X21)*DEL1
     +       - (E2*X43*Y31 + E6*Y43*X31 - E4*Y43*Y31 - E5*X43*X31)*DEL4
      AE(3) =  (E6*Y42C + E3*X42C - 2.D00*E5*X42*Y42) * DEL1
     +       + (E6*Y43C + E3*X43C - 2.D00*E5*X43*Y43) * DEL4
     +       + (E6*Y32C + E3*X32C - 2.D00*E5*X32*Y32) * DEL2
      AE(7) =  (E2*X41*Y42 + E6*Y41*X42 - E4*Y41*Y42 - E5*X41*X42)*DEL1
     +       + (E2*X31*Y32 + E6*X32*Y31 - E4*Y31*Y32 - E5*X31*X32)*DEL2
      AE(9) =- ((E2+E6)*X41*Y41 - E4*Y41C - E5*X41C) * DEL1
     +       - ((E2+E6)*X31*Y31 - E4*Y31C - E5*X31C) * DEL2
     +       - ((E2+E6)*X43*Y43 - E4*Y43C - E5*X43C) * DEL3
      AE(14)=  (E2*X31*Y21 + E6*X21*Y31 - E4*Y31*Y21 - E5*X31*X21)*DEL2
     +       + (E2*X43*Y42 + E6*X42*Y43 - E4*Y43*Y42 - E5*X43*X42)*DEL3
      AE(25)=  (E2*X41*Y21 + E6*X21*Y41 - E4*Y41*Y21 - E5*X41*X21)*DEL1
     +       - (E2*X43*Y32 + E6*Y43*X32 - E4*Y43*Y32 - E5*X43*X32)*DEL3
      AE(8) =- (E6*Y42*Y41 + E3*X41*X42 - E5*(X42*Y41+X41*Y42)) * DEL1
     +       - (E6*Y31*Y32 + E3*X31*X32 - E5*(X32*Y31+X31*Y32)) * DEL2
      AE(10)=  (E6*Y41C + E3*X41C - 2.D00*E5*X41*Y41) * DEL1
     +       + (E6*Y31C + E3*X31C - 2.D00*E5*X31*Y31) * DEL2
     +       + (E6*Y43C + E3*X43C - 2.D00*E5*X43*Y43) * DEL3
      AE(16)=- (E2*X21*Y32 + E6*Y21*X32 - E4*Y21*Y32 - E5*X21*X32)*DEL2
     +       + (E2*X41*Y43 + E6*X43*Y41 - E4*Y41*Y43 - E5*X41*X43)*DEL4
      AE(18)=  (E2*X21*Y31 + E6*X31*Y21 - E4*Y21*Y31 - E5*X21*X31)*DEL2
     +       + (E2*X42*Y43 + E6*Y42*X43 - E4*Y42*Y43 - E5*X42*X43)*DEL3
      AE(20)=- ((E2+E6)*Y21*X21 - E4*Y21C - E5*X21C) * DEL2
     +       - ((E2+E6)*X42*Y42 - E4*Y42C - E5*X42C) * DEL3
     +       - ((E2+E6)*X41*Y41 - E4*Y41C - E5*X41C) * DEL4
      AE(27)=  (E2*X42*Y32 + E6*Y42*X32 - E4*Y42*Y32 - E5*X42*X32)*DEL3
     +       + (E2*X41*Y31 + E6*Y41*X31 - E4*Y41*Y31 - E5*X41*X31)*DEL4
      AE(17)=  (E6*Y21*Y32 + E3*X21*X32 - E5*(Y21*X32+Y32*X21)) * DEL2
     +       - (E6*Y41*Y43 + E3*X41*X43 - E5*(Y41*X43+Y43*X41)) * DEL4
      AE(19)=- (E6*Y21*Y31 + E3*X21*X31 - E5*(Y21*X31+Y31*X21)) * DEL2
     +       - (E6*Y42*Y43 + E3*X43*X42 - E5*(Y42*X43+Y43*X42)) * DEL3
      AE(21)=  (E6*Y21C + E3*X21C - 2.D00*E5*X21*Y21) * DEL2
     +       + (E6*Y42C + E3*X42C - 2.D00*E5*X42*Y42) * DEL3
     +       + (E6*Y41C + E3*X41C - 2.D00*E5*X41*Y41) * DEL4
      AE(29)=- (E2*X21*Y42 + E6*X42*Y21 - E4*Y21*Y42 - E5*X21*X42)*DEL1
     +       - (E2*X31*Y43 + E6*Y31*X43 - E4*Y31*Y43 - E5*X31*X43)*DEL4
      AE(31)=  (E2*X21*Y41 + E6*X41*Y21 - E4*Y21*Y41 - E5*X21*X41)*DEL1
     +       - (E2*X32*Y43 + E6*X43*Y32 - E4*Y32*Y43 - E5*X32*X43)*DEL3
      AE(33)=  (E2*X32*Y42 + E6*Y32*X42 - E4*Y32*Y42 - E5*X32*X42)*DEL3
     +       + (E2*X31*Y41 + E6*X41*Y31 - E4*Y31*Y41 - E5*X31*X41)*DEL4
      AE(35)=- ((E6+E2)*X21*Y21 - E4*Y21C - E5*X21C) * DEL1
     +       - ((E2+E6)*X32*Y32 - E4*Y32C - E5*X32C) * DEL3
     +       - ((E2+E6)*X31*Y31 - E4*Y31C - E5*X31C) * DEL4
      AE(30)=  (E6*Y42*Y21 + E3*X42*X21 - E5*(X42*Y21+X21*Y42)) * DEL1
     +       + (E6*Y31*Y43 + E3*X31*X43 - E5*(Y31*X43+Y43*X31)) * DEL4
      AE(32)=- (E6*Y41*Y21 + E3*X41*X21 - E5*(Y21*X41+Y41*X21)) * DEL1
     +       + (E6*Y32*Y43 + E3*X32*X43 - E5*(X43*Y32+X32*Y43)) * DEL3
      AE(34)=- (E6*Y32*Y42 + E3*X32*X42 - E5*(Y32*X42+X32*Y42)) * DEL3
     +       - (E6*Y31*Y41 + E3*X31*X41 - E5*(Y31*X41+Y41*X31)) * DEL4
      AE(36)=  (E6*Y21C + E3*X21C - 2.D00*E5*X21*Y21) * DEL1
     +       + (E6*Y32C + E3*X32C - 2.D00*E5*X32*Y32) * DEL3
     +       + (E6*Y31C + E3*X31C - 2.D00*E5*X31*Y31) * DEL4
C
       END
