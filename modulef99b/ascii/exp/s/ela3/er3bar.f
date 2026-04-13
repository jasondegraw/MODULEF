      SUBROUTINE ER3BAR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,VOL,LVOL,
     + AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C  ---    SEGM 3BAR
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C  ----------
C  VOL(1,2)  :  MODULE DE YOUNG,SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : CC
C ....................................................................
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION VOL(*),AE(*),YM,ZI,ALPHA,AL,COT,SOT,HOT,
     + C2,S2,H2,CS,CH,HS,USAL,AA(6),XX,YY,ZZ,EPS,S
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,HOT,C2,S2,CS,H2,CH,HS,AL,
     + NWW(1000)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 21*NBREMO
      NSTOC  = 1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LVOL  = 2*NBREMO
      RETURN
C
    2 IF(INDICS-1) 3,4,4
    3 XX = DBLE(X(2))-DBLE(X(1))
      YY = DBLE(Y(2))-DBLE(Y(1))
      ZZ = DBLE(Z(2))-DBLE(Z(1))
      AL  = DSQRT(XX*XX+YY*YY+ZZ*ZZ)
      COT = XX/AL
      SOT = YY/AL
      HOT = ZZ/AL
      EPS = 1.D-03
      IF(DABS(COT).LT.EPS) COT = 0.D00
      IF(DABS(SOT).LT.EPS) SOT = 0.D00
      IF(DABS(HOT).LT.EPS) HOT = 0.D00
      C2 = COT*COT
      S2 = SOT*SOT
      H2 = HOT*HOT
      CS = SOT*COT
      CH = HOT*COT
      HS = HOT*SOT
      INDICS = 1
C
    4 YM = VOL(1)
      S  = VOL(2)
C
      USAL  = 1.D0/AL
      USAL  = YM*S*USAL
      AA(1) = C2*USAL
      AA(2) = S2*USAL
      AA(3) = H2*USAL
      AA(4) = CS*USAL
      AA(5) = CH*USAL
      AA(6) = HS*USAL
C
      AE(1) =   AA(1)
      AE(2) =   AA(4)
      AE(3) =   AA(2)
      AE(4) =   AA(5)
      AE(5) =   AA(6)
      AE(6) =   AA(3)
C
      AE(7)  = - AA(1)
      AE(8)  = - AA(4)
      AE(9)  = - AA(5)
      AE(10) =   AA(1)
C
      AE(11) = - AA(4)
      AE(12) = - AA(2)
      AE(13) = - AA(6)
      AE(14) =   AA(4)
      AE(15) =   AA(2)
C
      AE(16) = - AA(5)
      AE(17) = -AA(6)
      AE(18) = - AA(3)
      AE(19) = AA(5)
      AE(20) = AA(6)
      AE(21) = AA(3)
      END
