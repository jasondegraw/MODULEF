       SUBROUTINE TS2P3D(M,DM,NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +             NDSDE,X,Y,SURFAF,LSURFF,ARETEF,LARETF,NOREF,NDSM,
     +             NFPOBA,LCPT,BE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES (THERMIQUE)
C   ---   INTERPOLATION D HERMITE P3 PRIME (ON ELIMINE LE BARYCENTRE)
C         SUR UN TRIANGLE DROIT
C   PARAMETRES D'ENTREE :  VOIR TS2P1D
C   -------------------
C   VP  : TABLEAU CONTENANT LA VALEUR DES POLYNOMES DE BASE MULTIPLIE
C          PAR POIDS AUX POINTS D INTEGRATION NUMERIQUE
C   VPA : TABLEAU CONTENANT LA VALEUR DES POLYNOMES DE BASE MULTIPLIE
C          PAR POIDS AUX POINTS D INTEGRATION NUMERIQUE SELON LA FORMULE
C          GAUSS LEGENDRE POUR N=3
C    PARAMETRE RESULTAT :
C    --------------------
C    BE     : BE(NDSM,9) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C    +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : L. FERRAGUT  LAN  PARIS  JUIN 1980. (MODIF. INRIA 198
C    ...................................................................
      DOUBLE PRECISION TIERS,A1,B1,A2,B2,BB1,BB2,BB3
      PARAMETER (TIERS = 1.D0 / 3.D0)
      PARAMETER (SQRT15=3.872983346207417)
      PARAMETER (SQRT06=0.7745966692414834)
      PARAMETER (   A1 = (9.D0 - 2.D0 * SQRT15) / 21.D0,
     +              B1 = (6.D0 +        SQRT15) / 21.D0,
     +              A2 = (9.D0 + 2.D0 * SQRT15) / 21.D0,
     +              B2 = (6.D0 -        SQRT15) / 21.D0,
     +             BB1 = (1.D0 - SQRT06) / 2.D0,
     +             BB2 = 1.D0 / 2.D0,
     +             BB3 = (1.D0 + SQRT06) / 2.D0)
      REAL X(*),Y(*)
      DOUBLE PRECISION DM(*),VP(7,9),VPA(3,3,9),X21,Y21,X31,Y31,DELTA,
     +   A(9,9),DELTA1,DELTA2,DELTA3,BARYS(3,7),BARYL(2,3)
      DIMENSION M(*),SURFAF(NDSM,*),BE(NDSM,*),ARETEF(NDSM,3,*)
      INTEGER NOREF(*),NOTELF(*)
      COMMON/THELA0/I,INDICS,INDICH,I1,I2,I3,X21,Y21,X31,Y31,A,DELTA,J,
     +              K,L,LA,DELTA1,DELTA2,DELTA3,KK,NMMMM(835)
      DATA IA2P3D/0/
      DATA BARYS / TIERS, TIERS, TIERS,
     +             A1,    B1,    B1,
     +             B1,    B1,    A1,
     +             B1,    A1,    B1,
     +             B2,    B2,    A2,
     +             A2,    B2,    B2,
     +             B2,    A2,    B2 /
      DATA BARYL / BB3, BB1, BB2, BB2, BB1, BB3 /
C
      NTYTA2  = IINFO('REEL2')
      CALL TYPMOT(NTYTA2,NBREMO)
C
      N2P3D  = ICHAR4('2P3D')
      NMMAST = 9*NDSM
      NSTOC  = -1
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI = 2
         NTYTA = 2
         LSURFF = 7*NDSM
         LARETF = 3*NDSM
         CALL FINDEL(M,NTYTA2,N2P3D,IA2P3D,NFPOBA)
         RETURN
      END IF
C
      CALL FINDIA(N2P3D,IA2P3D)
      IF ( IA2P3D .LE. 0 ) CALL FINDEL(M,NTYTA2,N2P3D,IA2P3D,NFPOBA)
C     ATTENTION DECALAGE DE 2 MOTS (2 EN S 1 EN DP)
      IA1 = (IA2P3D+1)/NBREMO
      CALL TRTATA(DM(IA1+216+1),VP(1,1),63*NBREMO)
      CALL TRTATA(DM(IA1+279+1),VPA(1,1,1),81*NBREMO)
C
      IF ( INDICS .LE. 0 ) THEN
         X21=DBLE(X(2))-DBLE(X(1))
         X31=DBLE(X(3))-DBLE(X(1))
         Y21=DBLE(Y(2))-DBLE(Y(1))
         Y31=DBLE(Y(3))-DBLE(Y(1))
         DELTA=X21*Y31-X31*Y21
         INDICS=1
      END IF
C
C     -- CONTRIBUTION DE LA SURFACE DU TRIANGLE
C
      IAB = 0
      CALL READRE(NTYTA2,':::B',IAB,NBREMO*9*NDSM,M,NSORTI)
      IAB = (IAB-1) /NBREMO
      CALL AZEROD( NDSM,9,1,DM(IAB+1) )
C
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 5 I = 1,7
            XG = BARYS(1,I)*X(1) + BARYS(2,I)*X(2) + BARYS(3,I)*X(3)
            YG = BARYS(1,I)*Y(1) + BARYS(2,I)*Y(2) + BARYS(3,I)*Y(3)
            CALL SPUTTH('SOUR',NDSDE,XG,YG,0.,NDSM,SURFAF(1,I))
    5    CONTINUE
      END IF
      DO 50 J = 1 , NDSM
         DO 60 K = 1 , 9
         IIAB = IAB  + K + (J - 1) * 9
            DO 70 L=1,7
            DM(IIAB)=DM(IIAB)+VP(L,K)*DBLE(SURFAF(J,L))
   70       CONTINUE
         DM(IIAB)=DM(IIAB)*DELTA
   60    CONTINUE
   50 CONTINUE
C
C     --  CONTRIBUTION DES ARETES 1, 2, 3
C
      DO 250 IARETE = 1,3
         IF( NOREF(IARETE) .GT. 0 ) THEN
            IF (ABS(NOTELF(IARETE+1)) .GE. 20) THEN
               DO 240 I = 1,3
                  XG=X(IARETE)*BARYL(1,I)+X(MOD(IARETE,3)+1)*BARYL(2,I)
                  YG=Y(IARETE)*BARYL(1,I)+Y(MOD(IARETE,3)+1)*BARYL(2,I)
                  CALL SPUTTH('FLUX', NOREF(IARETE), XG, YG, 0.,
     +                        NDSM, ARETEF(1,I,IARETE))
  240          CONTINUE
            ENDIF
         ENDIF
  250 CONTINUE
C
      IF ( NOREF(1) .GT. 0 ) THEN
         DELTA1=DSQRT(X21*X21+Y21*Y21)
         DO 80 J=1,NDSM
            DO 90 K=1,2
               IIAB1 = IAB  + K + (J - 1) * 9
               DO 100 LA=1,3
            DM(IIAB1)=DM(IIAB1)+VPA(LA,1,K)*DBLE(ARETEF(J,LA,1))*DELTA1
                  KK=K+K+2
                  IIAB2 = IAB  + KK + (J - 1) * 9
            DM(IIAB2)=DM(IIAB2)+VPA(LA,1,KK)*DBLE(ARETEF(J,LA,1))*DELTA1
  100           CONTINUE
   90      CONTINUE
   80    CONTINUE
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         DELTA2=SQRT((X(3)-X(2))**2+(Y(3)-Y(2))**2)
         DO 110 J=1,NDSM
            DO 120 K=4,5
               IIAB1 = IAB  + K + (J - 1) * 9
               DO 130 LA=1,3
            DM(IIAB1)=DM(IIAB1)+VPA(LA,2,K)*DBLE(ARETEF(J,LA,2))*DELTA2
                  KK=K+K-1
                  IIAB2 = IAB  + KK + (J - 1) * 9
            DM(IIAB2)=DM(IIAB2)+VPA(LA,2,KK)*DBLE(ARETEF(J,LA,2))*DELTA2
  130          CONTINUE
  120       CONTINUE
  110    CONTINUE
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         DELTA3=DSQRT(X31*X31+Y31*Y31)
         DO 140 J=1,NDSM
            DO 150 K=1,3,2
               IIAB1 = IAB  + K + (J - 1) * 9
               DO 160 LA=1,3
            DM(IIAB1)=DM(IIAB1)+VPA(LA,3,K)*DBLE(ARETEF(J,LA,3))*DELTA3
  160          CONTINUE
  150       CONTINUE
            DO 170 K=7,8
               IIAB1 = IAB  + K + (J - 1) * 9
               DO 180 LA=1,3
            DM(IIAB1)=DM(IIAB1)+VPA(LA,3,K)*DBLE(ARETEF(J,LA,3))*DELTA3
  180          CONTINUE
  170       CONTINUE
  140    CONTINUE
      END IF
C
C     -- PASSAGE DES DEGRES DE LIBERTE SELON LES ARETES AUX DEGRES
C        DE LIBERTE SELON LA REFERENCE OXY
C
      IF ( INDICH .NE. 0 ) GO TO 300
      CALL AZEROD(9,9,1,A)
C
      A(1,1)=1.D0
      A(4,4)=1.D0
      A(7,7)=1.D0
      A(2,2)=X21
      A(3,2)=X31
      A(2,3)=Y21
      A(3,3)=Y31
      A(5,5)=DBLE(X(3))-DBLE(X(2))
      A(6,5)=-X21
      A(5,6)=DBLE(Y(3))-DBLE(Y(2))
      A(6,6)=-Y21
      A(8,8)=-X31
      A(9,8)=DBLE(X(2))-DBLE(X(3))
      A(8,9)=-Y31
      A(9,9)=DBLE(Y(2))-DBLE(Y(3))
      INDICH=1
C
C     --  CALCUL DU PRODUIT TB*A
C
  300 IABD = 0
      CALL READRE(NTYTA2,'::BD',IABD,NBREMO*9*NDSM,M,NSORTI)
      IABD = (IABD-1) / NBREMO
      CALL TAB0D(NDSM,9,9,DM(IAB+1),A,DM(IABD+1))
      IND = 1
      DO 301 I = 1,9
        DO 302 K = 1 , NDSM
        BE(K,I)  = DM(IABD + IND)
        IND = IND + 1
  302   CONTINUE
  301 CONTINUE
      END
