      SUBROUTINE ESAP2X(NBPOLY,NPI,POIDS,P26,DP26,NOTELM,
     +                  NOTELF,SURFAM,NOPTIO,TETA,SURFAF,SIG0,ARETEF,
     +                  R,Z,NDSDE,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES SECONDS MEMBRES DE L ELEMENT TRIA AP2C
C  ---  TRIANGLE P2 AXISYMETRIQUE THERMO-ELASTIQUE
C        VOIR ESAP2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1984   F. BAY
C  ...................................................................
      DOUBLE PRECISION SURFAM(*),ALF,TETA(NDSM,*),P1A,P2A,P3A,
     +                 BE(NDSM,*),SURFAF(NDSM,2,*),ARETEF(NDSM,2,*),
     +                 D1,D2,RR,F1,F2,DFM1,POIDEL,D2PI,POIDSA(3),XA(3),
     +                 A,G1,G2,G4,DP,ELAS,D,POIDS(*),RD,ZD,AUXI,
     +                 SIG0(NDSM,4,*),P26(6,*),DP26(2,6,*),
     +                 P1PA,P2PA,P3PA
      INTEGER NPOI(3)
      DIMENSION NOTELM(*),NOTELF(*),NOREF(*),R(*),Z(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              F1(7),F2(7),DFM1(4,7),DP(2,6,7),POIDEL(7),ELAS(10),
     +              IP(12),D2PI,A(4),G1(12),G2(12),G4(12,6),NXZ(520)
      DATA NPIA,POIDSA,XA/3, 0.277777777777D0,0.444444444444D0,
     +                       0.277777777777D0,0.1127015D0,0.5D0,
     +                       0.8872985D0/
C
      DATA NPOI/5, 3, 7/
C     POINTS D'INTEGRATION POUR LES CONTRAINTES INITIALES
      NPIC = 3
C
      IF ( INDICS .EQ. 0 ) THEN
C
C        CALCUL DE F1,F2,DFM1,DP
C
         CALL E2AP2C(NBPOLY,NPI,POIDS,P26,DP26,R,Z)
      END IF
C
C     INITIALISATION DE BE
C
      CALL AZEROD(NDSM,12,1,BE)
C
C     CONTRIBUTION DES EFFORTS SURFACIQUES
C     ------------------------------------
      IF ( NOTELF(1) .EQ. 20 ) THEN
         DO 1 L=1,NPI
            RD     = F1(L)
            ZD     = F2(L)
            ZN     = 0
            NCOMP  = 2
            CALL SPEFOO(NDSDE,RD,ZD,ZN,NDSM,NCOMP,SURFAF(1,1,L))
    1    CONTINUE
      END IF
C
      DO 5 I=1,NBPOLY
         DO 4 J=1,2
            I1 = IP(I + NBPOLY * (J-1))
            DO 3 N=1,NDSM
               D1 = 0.D0
               DO 2 L = 1,NPI
                  D1 = D1 + POIDEL(L) * P26(I,L) * SURFAF(N,J,L)
    2          CONTINUE
               BE(N,I1) = BE(N,I1) + D1
    3       CONTINUE
    4    CONTINUE
    5 CONTINUE
C
C     CONTRIBUTIONS DES EFFORTS SUR LES ARETES
C     ----------------------------------------
      DO 10 K=1,3
         IF ( NOREF(K) .NE. 0 ) THEN
            K1 = K + 1
            IF ( K1 .EQ. 4 ) K1 = 1
            K4 = K + 3
            IF ( NOTELF(K+1) .EQ. 20 ) THEN
               DO 6 L=1,NPIA
                  P1A = ( 1.D0 - XA(L) ) * ( 1.D0 - 2.D0 * XA(L) )
                  P2A =   XA(L) * ( 2.D0 * XA(L) - 1.D0 )
                  P3A = 4.D0 * ( 1.D0 - XA(L) ) * XA(L)
                  RD = R(K) * P1A +  R(K1) * P2A + R(K4) * P3A
                  ZD = Z(K) * P1A +  Z(K1) * P2A + Z(K4) * P3A
                  ZN = 0
                  L1 = L + NPIA * ( K - 1 )
                  NOSD  = NOREF(K)
                  NCOMP  = 2
                  CALL SPEFOF(NOSD,RD,ZD,ZN,NDSM,NCOMP,ARETEF(1,1,L1))
    6          CONTINUE
            END IF
            DO 9 L=1,NPIA
               P1A = ( 1.D0 - XA(L) ) * ( 1.D0 - 2.D0 * XA(L) )
               P2A =   XA(L) * ( 2.D0 * XA(L) - 1.D0 )
               P3A = 4.D0 * ( 1.D0 - XA(L) ) * XA(L)
               RR = R(K) * P1A +  R(K1) * P2A + R(K4) * P3A
               P1PA = 4.D0 * XA(L) - 3.D0
               P2PA = 4.D0 * XA(L) - 1.D0
               P3PA = 4.D0 - 8.D0 * XA(L)
               D1 = R(K) * P1PA +  R(K1) * P2PA + R(K4) * P3PA
               D2 = Z(K) * P1PA +  Z(K1) * P2PA + Z(K4) * P3PA
               D1 = D1 * D1 + D2 * D2
               D1 = D2PI * DSQRT(D1)
               L1 = L + NPIA * ( K - 1 )
               DO 8 J=1,2
                  I  = IP(K+(J-1)*NBPOLY)
                  I1 = IP(K1+(J-1)*NBPOLY)
                  I2 = IP(K+3+(J-1)*NBPOLY)
                  DO 7 N=1,NDSM
                     D = RR * D1 * POIDSA(L) * ARETEF(N,J,L1)
                     BE(N,I)  = BE(N,I)  + D * P1A
                     BE(N,I1) = BE(N,I1) + D * P2A
                     BE(N,I2) = BE(N,I2) + D * P3A
    7             CONTINUE
    8          CONTINUE
    9       CONTINUE
         END IF
   10 CONTINUE
C
C     CONTRIBUTIONS DES CONTRAINTES INITIALES
C     ---------------------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 15
      IF ( NOTELF(1) .EQ. 20 ) THEN
         DO 11 L=1,NPIC 
            LL = NPOI(L)
            RD     = F1(LL)
            ZD     = F2(LL)
            ZN     = 0
            NCOMP  = 4
            CALL SPSIGM(NDSDE,RD,ZD,ZN,NDSM,NCOMP,SIG0(1,1,L))
   11    CONTINUE
      END IF
C
      DO 14 L=1,NPIC
         LL = NPOI(L)
         D1 = POIDEL(LL)
         D  = D1 / F1(LL)
         DO 13 N=1,NDSM
            A(1) = SIG0(N,3,L) * D
            A(2) = SIG0(N,2,L) * D1
            A(3) = SIG0(N,4,L) * D1
            A(4) = SIG0(N,1,L) * D1
C
C           TP * A(1) + TDP * A(2 ET 3) => G1(1,6)
C
            CALL TAB0D(NBPOLY,1,1,P26(1,LL),A(1),G1)
            CALL TAB1D(NBPOLY,2,1,DP(1,1,LL),A(2),G1)
C
C           TDP * A(3 ET 4) => G1(7,12)
C
            CALL TAB0D(NBPOLY,2,1,DP(1,1,LL),A(3),G1(7))
            DO 12 I=1,12
               J = IP(I)
               BE(N,J) = BE(N,J) - G1(I)
   12       CONTINUE
   13    CONTINUE
   14 CONTINUE
C
C     CONTRIBUTIONS DES CONTRAINTES THERMIQUES
C     ----------------------------------------
C     CALCUL DANS TOUS LES CAS DE LA MATRICE D ELASTICITE E(10)
C
   15 CONTINUE
      IF ( NOPTIO .EQ. 4 ) RETURN
      IF ( INDICA .EQ. 0 ) THEN
C
         IF ( IABS( NOTELM(1) ) .EQ. 20 ) THEN
            ZN     = 0
            RD     = F1(1)
            ZD     = F2(1)
            NCOMP  = 1
            LONG = 2
            IF ( NOTELM(1) .EQ. - 20) LONG = 10
            CALL SPELAS(NDSDE,RD,ZD,ZN,LONG,NCOMP,SURFAM(1))
         END IF
C
         CALL E72AXY(NOTELM(1),SURFAM,ELAS)
         INDICA = 1
      END IF
C
      IF ( INDICP .EQ. 0 ) THEN
         ALF = SURFAM(11)
         IF ( IABS( NOTELM(1) ) .EQ. 20 ) THEN
            RD = F1(1)
            ZD = F2(1)
            ZN     = 0
            LONG   = 1
            CALL SPDILA(NDSDE,RD,ZD,ZN,LONG,LONG,ALF)
         END IF
         INDICP = 1
      END IF
C
      A(1) = ALF*ELAS(4) + ALF*ELAS(5) + ALF*ELAS(6)
      A(2) = ALF*ELAS(2) + ALF*ELAS(3) + ALF*ELAS(5)
      A(3) = ALF*ELAS(7) + ALF*ELAS(8) + ALF*ELAS(9)
      A(4) = ALF*ELAS(1) + ALF*ELAS(2) + ALF*ELAS(4)
C
      CALL AZEROD(12,6,1,G4)
C
      DO 17 L=1,NPI
         D    = POIDEL(L)
         DO 16 I=2,4
            G1(I) = D * A(I)
   16    CONTINUE
         D = D/F1(L)
         G1(1) = D * A(1)
C
C     TP * G1(1) + TDP * (G1(2),G1(3))
C
         CALL TAB0D(NBPOLY,1,1,P26(1,L),G1(1),G2)
         CALL TAB1D(NBPOLY,2,1,DP(1,1,L),G1(2),G2)
C
C           TDP * (G1(3),G1(4))
C
         CALL TAB0D(NBPOLY,2,1,DP(1,1,L),G1(3),G2(7))
C        G2 * P
         CALL AB1D(12,1,NBPOLY,G2,P26(1,L),G4)
   17 CONTINUE
C
C     TETA * G4  => BE = BE + G4(IP)
C
      DO 20 I=1,12
         L = IP(I)
         DO 19 N=1,NDSM
            D = 0.D0
            DO 18 J=1,NBPOLY
               D = D + TETA(N,J) * G4(I,J)
   18       CONTINUE
            BE(N,L) = BE(N,L) + D
   19    CONTINUE
   20 CONTINUE
      END
