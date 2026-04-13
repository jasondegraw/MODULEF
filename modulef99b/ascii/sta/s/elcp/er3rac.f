       SUBROUTINE ER3RAC(M,DM,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  Z,SUR,LSUR,AE,NFPOBA,LCPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE RIGIDITE POUR L'ELEMENT DE RACCORD
C  ---   QUAD3RAC.
C  PARAMETRES D'ENTREE:
C   NOCAL : NO D'APPEL DU SP  1:INITIALISATION DES CARACTERISTIQUES DE
C                               LA MATRICE
C                             2:CALCUL DE CETTE MATRICE
C   NOTEL : NOTEL(1) > 0 => ISOTROPE
C             '      < 0 => ANISOTROPE : NON PROGRAMME
C   NMMAST: NBRE DE MOTS DE LA MATRICE
C   NTYTA : TYPE DE LA MATRICE(5:REELLE DOUBLE PRECISION)
C   NINDI : NBRE D'INDICES (1)
C   NSTOC : CODE DE STOCKAGE (ICI=1:SYMETRIQUE)
C   X,Y,Z : COORDONNEES DES SOMMETS DE L'ELEMENT
C   SUR   : CAS ISOTROPE : PLAQUE 1 : SUR(1)=MODULE DE YOUNG
C                                     SUR(2)=COFFICIENT DE POISSON
C                                     SUR(3)=EPAISSEUR
C                                     SUR(4)=0. CONTRAINTES GLOBALES
C                                     SUR(4)=1. CONTRAINTES LOCALES
C                          PLAQUE 2 : SUR(5)=MODULE DE YOUNG
C                                     SUR(6)=COFFICIENT DE POISSON
C                                     SUR(7)=EPAISSEUR
C                                     SUR(8)=0. CONTRAINTES GLOBALES
C                                     SUR(8)=1. CONTRAINTES LOCALES
C                                     SUR(9)=COEFFICIENT DE RAIDEUR A
C                                            L ELASTICITE A LA CHARNIERE
C           CAS ANISOTROPE: PAS ENCORE PROGRAMME
C   LSUR  : NBRE DE MOTS DU TABLEAU SUR
C  PARAMETRES RESULTATS:
C   AE    : MATRICE DE RIGIDITE DE L'ELEMENT. SEULE LA PARTIE SUPERIEURE
C           DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE EST STOCKEE.
C           A(58,58) DONNE AE(1711)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: S. FAYOLLE                    1986
C ....................................................................
      DOUBLE PRECISION X42,X52,X62,Y42,Y52,Y62,Z42,Z52,Z62,DELTA,EL,
     +                 A1,A2,A1B,A2B,A(58,108),TAB(378),TRAV(18,18),
     +                 T1,T(3,3),XAIC,YAIC,ETA1,BG(2,3),ALONG(3),
     +                 XL1,YL1,XLL1,YLL1,XL2,YL,XLL2,YLL2,P1(9,2),
     +                 P2(9,2),P(18,4),GAUSS(2),C(10),ARELON,DSQRT
      DOUBLE PRECISION SUR,AE,B(5886),AUX(58,108),DM
      DIMENSION AE(*),SUR(*),NOTEL(*),X(*),Y(*),Z(*),M(*),
     +          XX(3),YY(3),ZZ(3),DM(*),IA(3),IC(3),CSI3(3),ETA3(3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/THELA0/INDICV,INDICS,INDICE,INDICP,NW1(8),DELTA,SOL(30,9),
     +              NW2(166),T1(3,3),CSI2(3),ETA2(3),NW3(550)
      DATA IA/2,3,1/
      DATA IC/3,1,2/
      DATA GAUSS/ -.577350269189626 D0 , .577350269189626 D0 /
  200 FORMAT(//,1X,'ERREUR ER3RAC : EL=',F6.2,' CAS CHARNIERE LIBRE PAS
     + ENCORE PROGRAMME ')
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      LOPT=NOTEL(1)
      IF (LOPT.LT.0) THEN
      WRITE (IMPRIM,200) LOPT
      STOP
      ENDIF
      NMMAST=1711*NBREMO 
      NSTOC=1
      IF(NOCAL-1)1,1,2
    1 NINDI=1
      LSUR=9*NBREMO
      RETURN
    2 CONTINUE
C
      CALL AZEROD(58,108,1,A)
      CALL AZEROD(378,1,1,TAB)
      CALL AZEROD(1711,1,1,AE)
      CALL AZEROD(5886,1,1,B)
C
      XX(1) = X(6)
      XX(2) = X(1)
      XX(3) = X(5)
      YY(1) = Y(6)
      YY(2) = Y(1)
      YY(3) = Y(5)
      ZZ(1) = Z(6)
      ZZ(2) = Z(1)
      ZZ(3) = Z(5)
      LSUR1 = 4*NBREMO
      CALL ERCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SUR,LSUR1,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 4 I=1,27
        DO 4 J=1,I
          K = (I * (I-1))/2 + J
          B(K)=TAB(K)
    4 CONTINUE
C
      CALL AZEROD(378,1,1,TAB)
      XX(1) = X(1)
      XX(2) = X(2)
      XX(3) = X(5)
      YY(1) = Y(1)
      YY(2) = Y(2)
      YY(3) = Y(5)
      ZZ(1) = Z(1)
      ZZ(2) = Z(2)
      ZZ(3) = Z(5)
      CALL ERCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SUR,LSUR1,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 5 I=1,27
        DO 5 J=1,I
          K=((I+27)*(I+26))/2 + (J+27)
          B(K)=TAB((I*(I-1))/2+J)
    5 CONTINUE
C
      CALL AZEROD(378,1,1,TAB)
      XX(1) = X(5)
      XX(2) = X(2)
      XX(3) = X(4)
      YY(1) = Y(5)
      YY(2) = Y(2)
      YY(3) = Y(4)
      ZZ(1) = Z(5)
      ZZ(2) = Z(2)
      ZZ(3) = Z(4)
      CALL ERCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SUR(5),LSUR1,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 6 I=1,27
        DO 6 J=1,I
          K=((I+54)*(I+53))/2 + (J+54)
          B(K)=TAB((I*(I-1))/2+J)
    6 CONTINUE
C
      CALL AZEROD(378,1,1,TAB)
      XX(1) = X(2)
      XX(2) = X(3)
      XX(3) = X(4)
      YY(1) = Y(2)
      YY(2) = Y(3)
      YY(3) = Y(4)
      ZZ(1) = Z(2)
      ZZ(2) = Z(3)
      ZZ(3) = Z(4)
      CALL ERCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SUR(5),LSUR1,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 7 I=1,27
        DO 7 J=1,I
          K=((I+81)*(I+80))/2 + (J+81)
          B(K)=TAB((I*(I-1))/2+J)
    7 CONTINUE
C
      J=10
      DO 8 I=1,9
        A(I,J)=1.D0
        A(I,J+18)=1.D0
        J=J+1
    8 CONTINUE
      J=37
      DO 9 I=10,16
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        A(I,J+45)=1.D0
        J=J+1
    9 CONTINUE
      J=44
      DO 10 I=17,18
        A(I,J)=1.D0
        J=J+1
   10 CONTINUE
      J=71
      DO 11 I=19,20
        A(I,J)=1.D0
        A(I,J+18)=1.D0
        J=J+1
   11 CONTINUE
      J=91
      DO 12 I=21,29
        A(I,J)=1.D0
        J=J+1
   12 CONTINUE
      J=73
      DO 13 I=30,38
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        J=J+1
   13 CONTINUE
      J=19
      DO 14 I=39,45
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        A(I,J+36)=1.D0
        J=J+1
   14 CONTINUE
      J=26
      DO 15 I=46,47
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        J=J+1
   15 CONTINUE
      J=62
      DO 16 I=48,49
        A(I,J)=1.D0
        J=J+1
   16 CONTINUE
      J=1
      DO 17 I=50,58
        A(I,J)=1.D0
        J=J+1
   17 CONTINUE
C
      CALL ABTAXD(58,108,A,B,AE,AUX,1)
C
C  CAS CHARNIERE ELASTIQUE
C
      CALL AZEROD(18,18,1,TRAV)
      CALL AZEROD(10,1,1,C)
C BOUCLE SUR LES DEUX POINTS D INTEGRATION
      DO 25 L=1,2
      XX(1) = X(2)
      YY(1) = Y(2)
      ZZ(1) = Z(2)
      XX(2) = X(5)
      YY(2) = Y(5)
      ZZ(2) = Z(5)
      XX(3) = X(1)
      YY(3) = Y(1)
      ZZ(3) = Z(1)
      CALL LOCALE (XX,YY,ZZ,T,CSI2,ETA2)
      CALL FBASE (CSI2,ETA2)
      EL=SUR(9)*0.5D0*DSQRT(DBLE(CSI2(2))**2 + DBLE(ETA2(2))**2)
C TEST CHARNIERE LIBRE NON PROGRAMMEE
      IF ( EL .LT. 0. ) THEN
        WRITE (IMPRIM,200) EL
        STOP
      END IF
C
      DO 18 I = 1,3
        I1 = IA(I)
        I3 = IC(I)
        BG(1,I) = CSI2(I3) - CSI2(I1)
        BG(2,I) = ETA2(I3) - ETA2(I1)
        ALONG(I) = BG(1,I)**2 + BG(2,I)**2
   18 CONTINUE
      ETA1 = (ALONG(2) - ALONG(1)) / ALONG(3)
      XAIC = -DBLE(CSI2(3)) + 0.5D0 * (1.D0 - ETA1) * DBLE(CSI2(1))
     +                        + 0.5D0 * (1.D0 + ETA1) * DBLE(CSI2(2))
      YAIC = -DBLE(ETA2(3)) + 0.5D0 * (1.D0 - ETA1) * DBLE(ETA2(1))
     +                        + 0.5D0 * (1.D0 + ETA1) * DBLE(ETA2(2))
      IF (ABS(XAIC) .LT. 1.E-05) XAIC = 0.D0
      DO 19 I=1,3
        DO 19 J=1,3
          T1(I,J) = T(I,J)
   19 CONTINUE
      A1 = XAIC * T1(1,1) + YAIC * T1(2,1)
      A2 = XAIC * T1(1,2) + YAIC * T1(2,2)
      XL1 = 0.5D0*(DBLE(CSI2(2))-DBLE(CSI2(1)))*GAUSS(L) +
     +      0.5D0*(DBLE(CSI2(2))+DBLE(CSI2(1)))
      YL1 = 0.5D0*(DBLE(ETA2(2))-DBLE(ETA2(1)))*GAUSS(L) +
     +      0.5D0*(DBLE(ETA2(2))+DBLE(ETA2(1)))
      XLL1 = XL1*XL1
      YLL1 = YL1*YL1
      CALL AZEROD(9,2,1,P1)
        DO 20 JJ=1,9
          P1(JJ,1) = SOL(22,JJ)+2*SOL(24,JJ)*XL1+SOL(25,JJ)*YL1+
     +               3*SOL(27,JJ)*XLL1+2*SOL(29,JJ)*XL1*YL1+
     +               SOL(30,JJ)*YLL1
          P1(JJ,2) = SOL(23,JJ)+SOL(25,JJ)*XL1+2*SOL(26,JJ)*YL1+
     +               3*SOL(28,JJ)*YLL1+SOL(29,JJ)*XLL1+
     +               2*SOL(30,JJ)*XL1*YL1
   20   CONTINUE
      XX(1) = X(2)
      YY(1) = Y(2)
      ZZ(1) = Z(2)
      XX(2) = X(5)
      YY(2) = Y(5)
      ZZ(2) = Z(5)
      XX(3) = X(4)
      YY(3) = Y(4)
      ZZ(3) = Z(4)
      CALL LOCALE (XX,YY,ZZ,T,CSI3,ETA3)
      CALL FBASE (CSI3,ETA3)
      DO 21 I = 1,3
        I1 = IA(I)
        I3 = IC(I)
        BG(1,I) = CSI3(I3) - CSI3(I1)
        BG(2,I) = ETA3(I3) - ETA3(I1)
        ALONG(I) = BG(1,I)**2 + BG(2,I)**2
   21 CONTINUE
      ETA1 = (ALONG(2) - ALONG(1)) / ALONG(3)
      XAIC = DBLE(CSI3(3)) - 0.5D0 * (1.D0 - ETA1) * DBLE(CSI3(1))
     +                     - 0.5D0 * (1.D0 + ETA1) * DBLE(CSI3(2))
      YAIC = DBLE(ETA3(3)) - 0.5D0 * (1.D0 - ETA1) * DBLE(ETA3(1))
     +                     - 0.5D0 * (1.D0 + ETA1) * DBLE(ETA3(2))
      IF (ABS(XAIC) .LT. 1.E-05) XAIC = 0.D0
      DO 22 I=1,3
        DO 22 J=1,3
          T1(I,J) = T(I,J)
   22 CONTINUE
      A1B = XAIC * T1(1,1) + YAIC * T1(2,1)
      A2B = XAIC * T1(1,2) + YAIC * T1(2,2)
      XL2 = 0.5D0*(DBLE(CSI3(2))-DBLE(CSI3(1)))*GAUSS(L) +
     +      0.5D0*(DBLE(CSI3(2))+DBLE(CSI3(1)))
      YL2 = 0.5D0*(DBLE(ETA3(2))-DBLE(ETA3(1)))*GAUSS(L) +
     +      0.5D0*(DBLE(ETA3(2))+DBLE(ETA3(1)))
      XLL2 = XL2*XL2
      YLL2 = YL2*YL2
      CALL AZEROD(9,2,1,P2)
        DO 23 JJ=1,9
          P2(JJ,1) = SOL(22,JJ)+2*SOL(24,JJ)*XL2+SOL(25,JJ)*YL2+
     +               3*SOL(27,JJ)*XLL2+2*SOL(29,JJ)*XL2*YL2+
     +               SOL(30,JJ)*YLL2
          P2(JJ,2) = SOL(23,JJ)+SOL(25,JJ)*XL2+2*SOL(26,JJ)*YL2+
     +               3*SOL(28,JJ)*YLL2+SOL(29,JJ)*XLL2+
     +               2*SOL(30,JJ)*XL2*YL2
   23   CONTINUE
      CALL AZEROD(18,4,1,P)
        DO 24 I=1,9
          DO 24 J=1,2
            P(I,J) = P1(I,J)
            P(I+9,J+2) = P2(I,J)
   24   CONTINUE
      C(1)=EL*A1*A1
      C(2)=EL*A1*A2
      C(3)=EL*A2*A2
      C(4)=-EL*A1*A1B
      C(5)=-EL*A2*A1B
      C(6)=EL*A1B*A1B
      C(7)=-EL*A1*A2B
      C(8)=-EL*A2*A2B
      C(9)=EL*A1B*A2B
      C(10)=EL*A2B*A2B
      CALL ABTAZD(18,4,P,C,TRAV,AUX,2)
   25 CONTINUE
C
      ARELON = DSQRT ( (DBLE(CSI2(2))-DBLE(CSI2(1)))**2 +
     +                 (DBLE(ETA2(2))-DBLE(ETA2(1)))**2 )
      DO 26 I=1,18
        DO 26 J=1,18
          TRAV(I,J) = 0.5D0*ARELON*TRAV(I,J)
   26 CONTINUE
      CALL AZEROD(58,18,1,A)
      A(16,1)=1.D0
      A(17,2)=1.D0
      A(18,3)=1.D0
      A(45,4)=1.D0
      A(46,5)=1.D0
      A(47,6)=1.D0
      A(7,7)=1.D0
      A(8,8)=1.D0
      A(9,9)=1.D0
      A(16,10)=1.D0
      A(19,11)=1.D0
      A(20,12)=1.D0
      A(45,13)=1.D0
      A(48,14)=1.D0
      A(49,15)=1.D0
      A(36,16)=1.D0
      A(37,17)=1.D0
      A(38,18)=1.D0
      CALL ABTAYD(58,18,A,TRAV,AE,AUX,2)
C
      END
