      SUBROUTINE ESACQH(M,NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFF,
     +                  LSURFF,POINT,LPOINT,NOREF,NDSM,BE)
C  ********************************************************************
C  BUT : CALCUL DES SECONDS MEMBRES ELEMENTAIRES DE L'ELEMENT SEGM ACQH
C  ---
C  PARAMETRES : VOIR BROCHURE 95 DU PRUGRAMME DE DOC ESXDOC
C  ----------
C  SURFF   : TABLEAU DES EFFORTS SURFACIQUES
C  POINT   : TABLEAU DES EFFORTS PONCTUELS
C  ********************************************************************
C  PROGRAMMEUR : I. BENMARIEM                        LAL   1986
C  ********************************************************************
      DIMENSION M(*),NOREF(*)
      REAL X(*),Y(*)
      DOUBLE PRECISION SURFF(NDSM,3,4),BE(NDSM,*),POINT(NDSM,*),
     +             XX,YY,AL,S,CA,SA,BE1,BE4,PI,C2,S2,CS,R,PB,PBP,
     +                 PBS,BBE(6),GAUSS(3),COEF(3),A,B,C,D,E,F
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,II,IPOL,CA,SA,CS,C2,
     +              S2,AL,PB(6,3),PBP(6,3),PBS(6,3),A,B,C,D,E,F,
     +              NWW(886)
      DATA PI/3.1415927D00/
      DATA GAUSS/0.112701654434204,0.5,0.887298345565796/
      DATA COEF/0.277777791023254,0.444444447755814,0.277777791023254/
C
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=6*NBREMO*NDSM
      NSTOC=-1
      IF(NOCAL.LE.1) THEN
         NINDI=2
         LSURFF=10*NBREMO*NDSM
         LPOINT=3*NBREMO*NDSM
         RETURN
      END IF
C
      IF(INDICS.LE.0) THEN
         XX=DBLE(X(2))-DBLE(X(1))
         YY=DBLE(Y(2))-DBLE(Y(1))
         AL=DSQRT(XX*XX+YY*YY)
         CA=-YY/AL
         SA=XX/AL
         C2=CA*CA
         S2=SA*SA
         CS=CA*SA
         INDICS=1
      END IF
C
C POLYNOMES DE BASE AUX POINTS DE GAUSS
C
      IF ( IPOL.LE.0) THEN
         DO 10 K=1,3
           S = GAUSS(K)
C
           PB(1,K) = 1.D0 - S
           PB(2,K) = 1.D0 - 3*S**2 + 2*S**3
           PB(3,K) = AL*(S - 2*S**2 + S**3)
           PB(4,K) = S
           PB(5,K) = 3*S**2 - 2*S**3
           PB(6,K) = AL*(- S**2 + S**3)
C
C  DERIVEES PREMIERES
C
           PBP(1,K) = - 1.D0/AL
           PBP(2,K) = (- 6*S + 6*S**2)/AL
           PBP(3,K) = 1.D0 - 4*S + 3*S**2
           PBP(4,K) = 1.D0/AL
           PBP(5,K) = (6*S - 6*S**2)/AL
           PBP(6,K) = - 2*S + 3*S**2
C
C  DERIVEES SECONDES
C
           PBS(1,K) = 0.D0
           PBS(2,K) = (- 6.D0 + 12*S)/AL**2
           PBS(3,K) = (- 4.D0 + 6*S)/AL
           PBS(4,K) = 0.D0
           PBS(5,K) = (6.D0 - 12*S)/AL**2
           PBS(6,K) = (- 2.D0 + 6*S)/AL
   10    CONTINUE
         IPOL=1
      END IF
C
C     CONTRIBUTION SURFACIQUE
C     -----------------------
C
      CALL AZEROD(NDSM,6,1,BE)
      DO 20 I=1,NDSM
        DO 50 K=1,3
          S = GAUSS(K)
          R = DBLE(X(1)) + S*SA*AL
          R = DABS(R)
C
C SI LES DONNEES SONT EN REPERE LOCAL:   CHANGEMENT DE BASE
C                                        ------------------
          IF(SURFF(I,1,4).GT.0) THEN
             BE1 = SURFF(I,1,K)
             SURFF(I,1,K) = BE1*SA + SURFF(I,2,K)*CA
             SURFF(I,2,K) = - BE1*CA + SURFF(I,2,K)*SA
    8     END IF
C
          BBE(1) = SURFF(I,1,K)*PB(1,K)
          BBE(2) = SURFF(I,2,K)*PB(2,K) + SURFF(I,3,K)*PBP(2,K)
          BBE(3) = SURFF(I,2,K)*PB(3,K) + SURFF(I,3,K)*PBP(3,K)
          BBE(4) = SURFF(I,1,K)*PB(4,K)
          BBE(5) = SURFF(I,2,K)*PB(5,K) + SURFF(I,3,K)*PBP(5,K)
          BBE(6) = SURFF(I,2,K)*PB(6,K) + SURFF(I,3,K)*PBP(6,K)
          DO 40 J=1,6
            BBE(J) = BBE(J)*R*COEF(K)
            BE(I,J) = BE(I,J) + BBE(J)
   40     CONTINUE
   50   CONTINUE
C
C     CONTRIBUTION DES POINTS
C     -----------------------
C        PRIS EN COMPTE LORS DE L'ASSEMBLAGE
C
        DO 12 J=1,6
          BE(I,J) = 2*PI*AL*BE(I,J)
   12   CONTINUE
   20 CONTINUE
C
      END
