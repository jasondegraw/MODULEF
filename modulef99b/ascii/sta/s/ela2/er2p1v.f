      SUBROUTINE ER2P1V(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,NDSDE,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE VISCOELASTIQUE DE RAIDEUR
C    ---   INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C    ----------                                                  
C    LES COEFFICIENTS DE VISCOELASTICITE SONT CONTENUS DANS LE TABLEAU
C    E(12): PARTIE REELLE DE E(I) PUIS PARTIE IMAGINAIRE DE E(I)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : NADIA LABED PARIS 6 1992
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE( *),X21,Y21,X31,Y31,X32,Y32,DELTA,
     +                 DELT,E,ES
      DIMENSION NOTEL(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,X21,X31,Y21,Y31,X32,Y32,DELTA,
     +              ES(12),E(12),NWW(958)
C
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO) 
      NMMAST = 78*NBREMO
      NSTOC  = 1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LSUR  = 12*NBREMO
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 X21  = DBLE(X(2)) - DBLE(X(1))
      Y21  = DBLE(Y(2)) - DBLE(Y(1))
      X31  = DBLE(X(3)) - DBLE(X(1))
      Y31  = DBLE(Y(3)) - DBLE(Y(1))
      X32  = DBLE(X(3)) - DBLE(X(2))
      Y32  = DBLE(Y(3)) - DBLE(Y(2))
      DELTA = X21*Y31 - X31*Y21
      INDICS = 1
C
    4 IF(INDICE) 5,5,10
    5 CONTINUE
      LOPT = NOTEL(1)
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XX =  ( X(1) + X(2) + X(3) ) / 3.
         YY =  ( Y(1) + Y(2) + Y(3) ) / 3.
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTEL(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SUR)
         LOPT = NOTEL(1) - 20
      END IF
      CALL V72ELA(LOPT,SUR,E)
      INDICE = 1
      CALL TRTATA(E,ES,24)
   10 CONTINUE
      DELT = 0.5D+00 / DELTA
      DO 11 J=1,12
         E(J) = ES(J) * DELT
   11 CONTINUE
C
C  -----      COEFFICIENT DE LA MATRICE ELEMENTAIRE     -----
C
      AE(1)  =   E(1)*Y32*Y32 - 2D0*E(7)*X32*Y32      + E(11)*X32*X32 
      AE(2)  = -(E(2)*Y32*Y32 - 2D0*E(8)*X32*Y32      + E(12)*X32*X32)
      AE(3)  = - AE(1)
      AE(4)  = -(E(3)+E(11))*Y32*X32  + E(7)*Y32*Y32    + E(9)*X32*X32  
      AE(5)  =-(-(E(4)+E(12))*Y32*X32  + E(8)*Y32*Y32   + E(10)*X32*X32)
      AE(6)  =   E(5)*X32*X32 - 2D0*E(9)*X32*Y32        + E(11)*Y32*Y32
      AE(7)  =   AE(5)
      AE(8)  = - AE(4)
      AE(9)  = -(E(6)*X32*X32 - 2D0*E(10)*X32*Y32      + E(12)*Y32*Y32)
      AE(10) = - AE(6)
      AE(11) = - E(1)*Y31*Y32 + E(7)*(X31*Y32 + X32*Y31) - E(11)*X31*X32
      AE(12) =-(-E(2)*Y31*Y32 + E(8)*(X31*Y32+X32*Y31)- E(12)*X31*X32)
      AE(13) =   E(3)*X32*Y31 - E(7)*Y32*Y31-E(9)*X32*X31 +E(11)*X31*Y32
      AE(14) =-(E(4)*X32*Y31- E(8)*Y32*Y31- E(10)*X32*X31+E(12)*X31*Y32)
      AE(15) =   E(1)*Y31*Y31 - 2D0*E(7)*X31*Y31         + E(11)*X31*X31
      AE(16) =   AE(12)
      AE(17) = - AE(11)
      AE(18) =   AE(14)
      AE(19) = - AE(13)
      AE(20) = -(E(2)*Y31*Y31 - 2D0*E(8)*X31*Y31      + E(12)*X31*X31)
      AE(21) = - AE(15)
      AE(22) =   E(3)*X31*Y32- E(7)*Y31*Y32- E(9)*X31*X32+ E(11)*X32*Y31
      AE(23) =-(E(4)*X31*Y32- E(8)*Y31*Y32- E(10)*X31*X32+E(12)*X32*Y31)
      AE(24) = - E(5)*X31*X32 + E(9)*(X32*Y31 + X31*Y32) - E(11)*Y31*Y32
      AE(25) =-(-E(6)*X31*X32+ E(10)*(X32*Y31+X31*Y32)- E(12)*Y31*Y32)
      AE(26) = - (E(3) + E(11))*X31*Y31 + E(7)*Y31*Y31    + E(9)*X31*X31
      AE(27) =-(-(E(4)+E(12))*X31*Y31 + E(8)*Y31*Y31 + E(10)*X31*X31)
      AE(28) =   E(5)*X31*X31 - 2D0*E(9)*X31*Y31         + E(11)*Y31*Y31
      AE(29) =   AE(23)
      AE(30) = - AE(22)
      AE(31) =   AE(25)
      AE(32) = - AE(24)
      AE(33) =   AE(27)
      AE(34) = - AE(26)
      AE(35) = -(E(6)*X31*X31 - 2D0*E(10)*X31*Y31      + E(12)*Y31*Y31)
      AE(36) = - AE(28)
      AE(37) =   E(1)*Y21*Y32 - E(7)*(X21*Y32 + X32*Y21) + E(11)*X21*X32
      AE(38) = -(E(2)*Y21*Y32- E(8)*(X21*Y32+X32*Y21) + E(12)*X21*X32)
      AE(39) = -E(3)*X32*Y21 + E(7)*Y32*Y21+E(9)*X32*X21 - E(11)*X21*Y32
      AE(40)=-(-E(4)*X32*Y21+ E(8)*Y32*Y21+E(10)*X32*X21- E(12)*X21*Y32)
      AE(41) = - E(1)*Y21*Y31 + E(7)*(X21*Y31 + X31*Y21) - E(11)*X21*X31
      AE(42) =-(-E(2)*Y21*Y31 + E(8)*(X21*Y31+X31*Y21)- E(12)*X21*X31)
      AE(43) =   E(3)*X31*Y21- E(7)*Y31*Y21- E(9)*X31*X21+ E(11)*X21*Y31
      AE(44) =-(E(4)*X31*Y21-E(8)*Y31*Y21- E(10)*X31*X21+ E(12)*X21*Y31)
      AE(45) =   E(1)*Y21*Y21 - 2D0*E(7)*X21*Y21         + E(11)*X21*X21
      AE(46) =   AE(38)
      AE(47) = - AE(37)
      AE(48) =   AE(40)
      AE(49) = - AE(39)
      AE(50) =   AE(42)
      AE(51) = - AE(41)
      AE(52) =   AE(44)
      AE(53) = - AE(43)
      AE(54) =-( E(2)*Y21*Y21 - 2D0*E(8)*X21*Y21      + E(12)*X21*X21)
      AE(55) = - AE(45)
      AE(56) = -E(3)*X21*Y32 + E(7)*Y21*Y32+E(9)*X21*X32 - E(11)*X32*Y21
      AE(57)=-(-E(4)*X21*Y32+ E(8)*Y21*Y32+ E(10)*X21*X32-E(12)*X32*Y21)
      AE(58) =   E(5)*X21*X32 - E(9)*(X32*Y21 + X21*Y32) + E(11)*Y21*Y32
      AE(59) = -(E(6)*X21*X32 - E(10)*(X32*Y21+X21*Y32)+ E(12)*Y21*Y32)
      AE(60) =  E(3)*X21*Y31 - E(7)*Y21*Y31-E(9)*X21*X31 + E(11)*X31*Y21
      AE(61) =-(E(4)*X21*Y31- E(8)*Y21*Y31- E(10)*X21*X31+E(12)*X31*Y21)
      AE(62) = - E(5)*X21*X31 + E(9)*(X31*Y21 + X21*Y31) - E(11)*Y21*Y31
      AE(63) =-(-E(6)*X21*X31+ E(10)*(X31*Y21+X21*Y31)- E(12)*Y21*Y31)
      AE(64) = - (E(3) + E(11))*X21*Y21 + E(7)*Y21*Y21    + E(9)*X21*X21
      AE(65) = -(-(E(4) + E(12))*X21*Y21 + E(8)*Y21*Y21 + E(10)*X21*X21)
      AE(66) =   E(5)*X21*X21 - 2D0*E(9)*X21*Y21         + E(11)*Y21*Y21
      AE(67) =   AE(57)
      AE(68) = - AE(56)
      AE(69) =   AE(59)
      AE(70) = - AE(58)
      AE(71) =   AE(61)
      AE(72) = - AE(60)
      AE(73) =   AE(63)
      AE(74) = - AE(62)
      AE(75) =   AE(65)
      AE(76) = - AE(64)
      AE(77) = -(E(6)*X21*X21 - 2D0*E(10)*X21*Y21     +  E(12)*Y21*Y21)
      AE(78) = - AE(66)
C
      END
