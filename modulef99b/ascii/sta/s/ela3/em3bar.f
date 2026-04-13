      SUBROUTINE EM3BAR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,VOL,LVOL,
     + AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE MASSE ELEMENTAIRE DE L'ELEMENT
C  ---   SEGM 3BAR
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C  ----------
C  VOL(1,2) = MASSE VOLUMIQUE DU SEGMENT , SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : CC
C  ...................................................................
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION VOL(*),AE(*),DEN,AL,S,AM,COT,SOT,HOT,C2,S2,
     + H2,CS,CH,HS,XX,YY,ZZ,AML,AA(6),EPS
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,HOT,C2,S2,CS,H2,CH,HS,AL,
     + NWW(1000)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC  = 1
      NMMAST = 21*NBREMO
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LVOL  = 2*NBREMO
      RETURN
C
    2 DEN = VOL(1)
      S   = VOL(2)
      IF(INDICS-1) 3,4,4
    3 XX = DBLE(X(2))-DBLE(X(1))
      YY = DBLE(Y(2))-DBLE(Y(1))
      ZZ = DBLE(Z(2))-DBLE(Z(1))
      AL = DSQRT(XX*XX+YY*YY+ZZ*ZZ)
      COT = XX / AL
      SOT = YY / AL
      HOT = ZZ / AL
      EPS = 1.D-03
      IF(DABS(COT).LT.EPS) COT=0.D00
      IF(DABS(SOT).LT.EPS) SOT=0.D00
      IF(DABS(HOT).LT.EPS) HOT=0.D00
      C2 = COT*COT
      S2 = SOT*SOT
      H2 = HOT*HOT
      CS = COT*SOT
      CH = COT*HOT
      HS = HOT*SOT
      INDICS = 1
    4 AML  = DEN*S*AL
      AML  = AML/6.D00
C
      AA(1)  = AML*C2
      AA(2)  = AML*S2
      AA(3)  = AML*H2
      AA(4)  = AML*CS
      AA(5)  = AML*CH
      AA(6)  = AML*HS
C
      AE(1)  = 2.D00*AA(1)
      AE(2)  = 2.D00*AA(4)
      AE(3)  = 2.D00*AA(2)
      AE(4)  = 2.D00*AA(5)
      AE(5)  = 2.D00*AA(6)
      AE(6)  = 2.D00*AA(3)
C
      AE(7)  = AA(1)
      AE(8)  = AA(4)
      AE(9) =  AA(5)
      AE(10) = AE(1)
C
      AE(11) = AA(4)
      AE(12) = AA(2)
      AE(13) = AA(6)
      AE(14) = AE(2)
      AE(15) = AE(3)
C
      AE(16) = AA(5)
      AE(17) = AA(6)
      AE(18) = AA(3)
      AE(19) = AE(4)
      AE(20) = AE(5)
      AE(21) = AE(6)
C
      END
