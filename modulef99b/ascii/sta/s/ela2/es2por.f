      SUBROUTINE ES2POR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,  
     +                  SUR,LSUR,POINT,LPOINT,NOREF,NDSM,BE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES (ELASTICITE)
C  ---   SEGM 2POR ( POUTRE U,V,TETA )
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ESXDOC
C  ----------
C  SUR    : TABLEAU DES EFFORTS LINEIQUES ( EN X , EN Y , MOMENT )
C  POINT  : TABLEAU DES EFFORTS PONCTUELS ( EN BOUT DE STRUCTURE )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D LEROY IRIA NOVEMBRE 1979
C  ...................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(NDSM,*),BE(NDSM,*),POINT(NDSM,*),
     +                 XX,YY,AL,COT,SOT,C2,S2,CS,BE1,BE4
      DIMENSION NOREF(*)
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,C2,S2,CS,AL,NWW(1008)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 6*NBREMO*NDSM
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 2
      LSUR  = 3*NBREMO * NDSM
      LPOINT= 3*NBREMO * NDSM
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 XX  = DBLE(X(2))-DBLE(X(1))
      YY  = DBLE(Y(2))-DBLE(Y(1))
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
C     CONTRIBUTION LINEIQUE
C     ---------------------
    4 CONTINUE
C
C      CHANGEMENT DE BASE
C      ------------------
       DO 5 I=1,NDSM
          BE1 = SUR(I,1)
          SUR(I,1) = BE1*COT + SUR(I,2)*SOT
          SUR(I,2) = - BE1*SOT + SUR(I,2)*COT
    5 CONTINUE
C
      DO 6 I=1,NDSM
         BE(I,1) =AL*SUR(I,1) / 2.D0
         BE(I,2) =AL*SUR(I,2) / 2.D0 - SUR(I,3)
         BE(I,3) = AL*AL * SUR(I,2) / 12.D0
         BE(I,4) =   BE(I,1)
         BE(I,5) =  AL*SUR(I,2)/2.D0 + SUR(I,3)
         BE(I,6) = - BE(I,3)
    6 CONTINUE
C
C     CONTRIBUTION DES POINTS
C     -----------------------
C     ( FAIT DANS L'ASSEMBLAGE )
C     CHANGEMENT DE BASE
C     ------------------
      DO 8 I=1,NDSM
         BE1 = BE(I,1)
         BE(I,1) = BE1*COT - BE(I,2)*SOT
         BE(I,2) = BE1*SOT + BE(I,2)*COT
         BE4 = BE(I,4)
         BE(I,4) = BE4*COT - BE(I,5)*SOT
         BE(I,5) = BE4*SOT + BE(I,5)*COT
    8 CONTINUE
      END
