      SUBROUTINE EC3BAR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     + Z,VOL,LVOL,NSIGMA,XSIGMA,DSIGMA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DES COEFFICIENTS PERMETTANT LE CALCUL DE L EFFORT
C  NORMAL.
C  ---    SEGM 3BAR
C  PARAMETRES : VOIR BROCHURE 95
C   -----------------------------------------------------------------
C  VOL(1,2)  :  MODULE DE YOUNG,SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : CC
C  ...................................................................
      REAL X(2),Y(2),Z(2)
      DIMENSION NSIGMA(10),XSIGMA(3)
      DOUBLE PRECISION VOL(2),DSIGMA(1,6),YM,AL,COT,SOT,
     +          HOT,C2,S2,CS,H2,CH,HS,USAL,AA,XX,YY,ZZ,EPS
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,HOT,C2,S2,CS,H2,CH,
     + HS,AL,NWW(1000)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 14 + 6*NBREMO  
      NSTOC  = -1
C
      IF(NOCAL.EQ.1) THEN
C
      NINDI = 1
      LVOL  = 2*NBREMO
C
      ELSE
C
       IF(INDICS.NE.1) THEN
C
       XX = DBLE(X(2))-DBLE(X(1))
       YY = DBLE(Y(2))-DBLE(Y(1))
       ZZ = DBLE(Z(2))-DBLE(Z(1))
       AL  = DSQRT(XX*XX+YY*YY+ZZ*ZZ)
       COT = XX/AL
       SOT = YY/AL
       HOT  = ZZ/AL
       EPS = 1.D-03
       IF(DABS(COT).LT.EPS) COT = 0.D00
       IF(DABS(SOT).LT.EPS) SOT = 0.D00
       IF(DABS(HOT).LT.EPS) HOT = 0.D00
       C2 = COT*COT
       S2 = SOT*SOT
       CS = SOT*COT
       CH = COT*HOT
       HS = HOT*SOT
       H2 = HOT*HOT
       INDICS = 1
       ENDIF
C
C   CALCUL DES CONTRAINTES ELEMENTAIRES
C --- PREMIERE PARTIE DU TABLEAU
       NSIGMA(1)= 1
       NSIGMA(2)= 10
       NSIGMA(3)= 14
       NSIGMA(4)= 2
       NSIGMA(5)= 3
       NSIGMA(6)= 1
       NSIGMA(7)= NTYTA
       NSIGMA(8)= 1
       NSIGMA(9)= 6
       NSIGMA(10)= 0
C --- DEUXIEME PARTIE DU TABLEAU
       XSIGMA(1)= (X(1)+X(2))/2.
       XSIGMA(2)= (Y(1)+Y(2))/2.
       XSIGMA(3)= (Z(1)+Z(2))/2.
C --- TROISIEME PARTIE DU TABLEAU
       YM = VOL(1)*VOL(2)
       USAL  = 1.D0/AL
       AA = YM*USAL
C
       DSIGMA(1,1)= -AA*COT
       DSIGMA(1,2)= -AA*SOT
       DSIGMA(1,3)= -AA*HOT
       DSIGMA(1,4)= -DSIGMA(1,1)
       DSIGMA(1,5)= -DSIGMA(1,2)
       DSIGMA(1,6)= -DSIGMA(1,3)
      END IF
      END
