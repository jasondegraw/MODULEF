      SUBROUTINE ES3BAR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                 Z,VOL,LVOL,POINT,LPOINT,NOREF,NDSM,BE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES (ELASTICITE)
C  ---   SEGM 3BAR
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C  ----------
C  VOL    : TABLEAU DES EFFORTS REPARTIS
C  POINT  : TABLEAU DES EFFORTS PONCTUELS ( EN BOUT DE STRUCTURE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : CC
C  ...................................................................
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION VOL(NDSM,*),BE(NDSM,*),POINT(NDSM,*),
     +                 XX,YY,ZZ,AL,COT,SOT,HOT,C2,S2,H2,CS,CH,HS,
     + P
      DIMENSION NOREF(*)
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,HOT,C2,S2,H2,CS,CH,HS,AL,
     + NWW(1000)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 6*NBREMO*NDSM
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 2
      LVOL  = 3*NBREMO * NDSM
      LPOINT= 3*NBREMO * NDSM
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 XX  = DBLE(X(2))-DBLE(X(1))
      YY  = DBLE(Y(2))-DBLE(Y(1))
      ZZ  = DBLE(Z(2))-DBLE(Z(1))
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
      CH = COT*HOT
      HS = HOT*SOT
      INDICS = 1
C
C     PRISE EN COMPTE DES EFFORTS UNIFORMEMENTS REPARTIS
C     --------------------------------------------------
    4 CONTINUE
C
C      ------------------
      DO 5 I=1,NDSM
            P = COT*VOL(I,1) + SOT*VOL(I,2) + HOT*VOL(I,3)
            P = P*AL/2.D00
C
      BE(I,1) = P*COT
      BE(I,2) = P*SOT
      BE(I,3) = P*HOT
      BE(I,4) = BE(I,1)
      BE(I,5) = BE(I,2)
      BE(I,6) = BE(I,3)
C
    5 CONTINUE
C
      END
