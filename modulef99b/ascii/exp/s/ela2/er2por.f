      SUBROUTINE ER2POR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SUR,LSUR,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C  ---    SEGM 2POR  ( POUTRE U,V,TETA )
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C  ----------
C  SUR(1,2,3)  :  MODULE DE YOUNG,INERTIE,SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : J VAZEILLES  CEBTP  D LEROY PL GEORGE
C  ...................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),YM,ZI,ALPHA,AL,S,COT,SOT,
     +                 C2,S2,CS,USAL,AA(5),XX,YY,EPS
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,C2,S2,CS,AL,NWW(1008)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 21*NBREMO
      NSTOC  = 1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LSUR  = 3*NBREMO
      RETURN
C
    2 IF(INDICS-1) 3,4,4
    3 XX = DBLE(X(2))-DBLE(X(1))
      YY = DBLE(Y(2))-DBLE(Y(1))
      AL  = DSQRT(XX*XX+YY*YY)
      COT = XX/AL
      SOT = YY/AL
      EPS = 1.D-03
      IF(DABS(COT).LT.EPS) COT = 0.D00
      IF(DABS(SOT).LT.EPS) SOT = 0.D00
      C2 = COT*COT
      S2 = SOT*SOT
      CS = SOT*COT
      INDICS = 1
C
    4 YM = SUR(1)
      ZI = SUR(2)
      S  = SUR(3)
C
      USAL  = 1.D0/AL
      AA(1) = YM*S*USAL
      AA(2) = 2.D0*YM*ZI*USAL
      AA(3) = 2.D0*AA(2)
      AA(4) = (AA(2)+AA(3))*USAL
      AA(5) = 2.D0*AA(4)*USAL
C BLOC AA.
      AE(1) =   AA(1)*C2+AA(5)*S2
      AE(2) =   (AA(1)-AA(5))*CS
      AE(3) =   AA(1)*S2+AA(5)*C2
      AE(4) = - AA(4)*SOT
      AE(5) =   AA(4)*COT
      AE(6) =   AA(3)
C BLOC AB.
      AE(7)  = - AE(1)
      AE(8)  = - AE(2)
      AE(9)  = - AE(4)
      AE(11) =   AE(8)
      AE(12) = - AE(3)
      AE(13) = - AE(5)
      AE(16) =   AE(4)
      AE(17) =   AE(5)
      AE(18) =   AA(2)
C BLOC BB .
      AE(10) =   AE(1)
      AE(14) =   AE(2)
      AE(15) =   AE(3)
      AE(19) = - AE(4)
      AE(20) = - AE(5)
      AE(21) =   AE(6)
      END
