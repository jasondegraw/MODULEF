      SUBROUTINE ES3POR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,Z,VOL,LVOL,
     + POINT,LPOINT,VOLM,LVOLM,NOREF,NDSM,BE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DES NDSM SECONDS MEMBRES EQUIVALENTS
C  ---    SEGM 3POR
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C  ----------
C  VOLM(1,2,3,4,5,6,7)  : VOIR ER3POR
C   VOL                 : COMPOSANTES DE L EFFORT ET DU MOMENT
C                         UNIFORMEMENT REPARTIS .
C POINT                 : COMPOSANTES DE L EFFORT ET DU MOMENT
C                         PONCTUELS
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : C.COMPE INRIA AOUT 1986
C ...................................................................
      INTEGER A(3,3)
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION VOL(NDSM,*),BE(NDSM,*),VOLM(*),POINT(NDSM,*),
     + AL,AL2,PR(3,3),MC(3,3),HS(3,3),LAMBDA(3,3),C2(6),S2(6),H2(6),
     + VAR1F,VAR2F,VAR1M,VAR2M,VAR
      COMMON/THELA0/I,INDICS,K,L,C2,S2,H2,HS,AL,AL2,LAMBDA,MC,
     + NWW(926)
      DATA ((A(I1,I2),I1=1,3),I2=1,3) /1,2,4,2,3,5,4,5,6/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
C
      NMMAST = 12*NBREMO*NDSM
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 2
      LVOLM  = 8*NBREMO
      LPOINT = 6*NBREMO*NDSM
      LVOL   = 6*NBREMO*NDSM
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 CALL TH3POR(X,Y,Z,VOLM(1),VOLM(2),VOLM(3))
      INDICS = 1
C
    4 VAR = AL/2.D00
      DO 20 I1=1,3
        DO 21 I2=1,3
         PR(I1,I2) = C2(A(I1,I2))*VAR
   21   CONTINUE
   20 CONTINUE
C
      DO 30 I=1,NDSM
        DO 31 I1=1,3
C         CALCUL DE VARIABLES INTERMEDIAIRES
          VAR1F = 0.D00
          VAR1M = 0.D00
          VAR2M = 0.D00
           DO 32 I2 =1,3
             VAR1F = VAR1F + MC(I1,I2)*VOL(I,I2+3)
             VAR1M = VAR1M + MC(I1,I2)*VOL(I,I2)
             VAR2M = VAR2M + PR(I1,I2)*VOL(I,I2+3)
   32     CONTINUE
          VAR2F = AL*VOL(I,I1)/2.D00
          VAR1M = VAR1M*AL2/12.D00
C ------------- FORCE EQUIVALENTE EN A:
          BE(I,I1) = VAR2F+VAR1F
C ------------- FORCE EQUIVALENTE EN B:
          BE(I,I1+6) = VAR2F-VAR1F
C ------------- MOMENT EQUIVALENT EN A
          BE(I,I1+3) = VAR1M + VAR2M
C ------------- MOMENT EQUIVALENT EN B
          BE(I,I1+9) =  VAR2M - VAR1M
   31  CONTINUE
   30 CONTINUE
      END
