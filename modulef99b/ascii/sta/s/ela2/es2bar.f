      SUBROUTINE ES2BAR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,POINT,LPOINT,NOREF,NDSM,BE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES (ELASTICITE)
C  ---   SEGM 2BAR ( BARRE U,V )
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SUR    : TABLEAU DES EFFORTS LINEIQUES ( EN X , EN Y  )
C  L'UTILISATION DE CE TABLEAU N'A PAS ETE PROGRAMEE!!
C  POINT  : TABLEAU DES EFFORTS PONCTUELS ( APPLIQUES AUX NOEUDS )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B.ROUSSELET UNIVERSITE DE NICE ET INRIA 1986
C  ...................................................................
      REAL X(2),Y(2)
      DOUBLE PRECISION SUR(NDSM,*),BE(NDSM,*),POINT(NDSM,*),
     +                 XX,YY,AL,COT,SOT,C2,S2,CS,BE1,BE4
      DIMENSION NOREF(*)
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,C2,S2,CS,AL,NWW(1008)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 4*NBREMO*NDSM
      NSTOC  = -1
C
      IF(NOCAL.EQ.1) THEN
C
         NINDI = 2
         LSUR  = 2 * NBREMO * NDSM
         LPOINT= 2 * NBREMO * NDSM
C
      ELSE
C
C
      IF(INDICS.NE.1) THEN
C
      XX  = DBLE(X(2))-DBLE(X(1))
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
      ENDIF
C     CONTRIBUTION LINEIQUE PAS PREVUE POUR CET ELEMENT
C     ---------------------
C     INITIALISATION A ZERO DES EFFORTS REPARTIS
C      ------------------
      DO 5 I=1,NDSM
      DO 5 J=1,4
      BE(I,J) = 0.
    5 CONTINUE
C
C     CONTRIBUTION DES POINTS
C     -----------------------
C     ( FAIT DANS L'ASSEMBLAGE )
C     ------------------
C
      ENDIF
C
      END
