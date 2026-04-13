      SUBROUTINE TSAQ2X(NBPOLY,NPI,POIDS,POL,DPOL,NOTELM,NOTELF,
     +                  SURFAM,ALFA,NOPTIO,DUDT,SURFAF,ARETEF,
     +                  R,Z,NDSDE,NOREF,NDSM,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES SECONDS MEMBRES DE L ELEMENT QUAD AQ2C
C ---
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : POIDS DE LA FORMULE D INTEGRATION SUR LE RECTANGLE
C POL    : POL(I,L) = PI(RL,ZL)
C DPOL   : DPOL(I,J,L) = DPJ / DXI (RL,ZL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DOUBLE PRECISION POL,DPOL,F1,F2,DFM1,D2PI,POIDEL,POIDSA,XA,
     +                 D,D1,D2,RR,DP,CONDUC,FP,FFF,FF,TPFP,
     +                 Q1A,Q2A,Q3A,P1PA,P2PA,P3PA
      DIMENSION SURFAM(*),DUDT(NDSM,*),SURFAF(NDSM,*),
     +          ARETEF(NDSM,*),BE(NDSM,*),IP(16),R(*),Z(*),POL(8,*),
     +          DPOL(2,8,*),NOTELM(*),NOTELF(*),NOREF(*),POIDS(*),
     +          POIDSA(3),XA(3),ALFA1(2)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(9),F2(9),DFM1(4,9),POIDEL(9),DP(2,8,9),
     +              FP(8),FFF(4),FF(4),TPFP(8,16),NZX(316)
      DATA IP/1,3,5,7,9,11,13,15,2,4,6,8,10,12,14,16/
      DATA NPIA,POIDSA,XA/3, 0.277777777777D0,0.444444444444D0,
     +                       0.277777777777D0,0.1127015D0,0.5D0,
     +                       0.8872985D0/
C
      IF ( INDICS .EQ. 0 ) THEN
C
C        CALCUL DE F1,F2,DFM1,DP
C        -----------------------
         CALL T1AQ2C(NBPOLY,NPI,POIDS,POL,DPOL,R,Z)
      END IF
C
C     INITIALISATION DE BE
C     --------------------
      CALL AZEROR(NDSM,8,1,BE)
C
C     CONTRIBUTION DES CHALEURS SURFACIQUES
C     ------------------------------------
      IF ( NOTELF(1) .EQ. 20 ) THEN
         DO 1 L=1,NPI
            RD     = F1(L)
            ZD     = F2(L)
            LONG   = NDSM
            ZN     = 0.
            CALL SPUTTH('SOUR',NDSDE,RD,ZD,ZN,LONG,SURFAF(1,L))
    1    CONTINUE
      END IF
C
      DO 4 I=1,NBPOLY
         DO 3 N=1,NDSM
            D1 = 0.D0
            DO 2 L = 1,NPI
               D1 = D1 + POIDEL(L) * POL(I,L) * SURFAF(N,L)
    2       CONTINUE
            BE(N,I) = BE(N,I) + D1
    3    CONTINUE
    4 CONTINUE
C
C     CONTRIBUTION DES CHALEURS SUR LES ARETES
C     ----------------------------------------
      DO 8 K=1,4
         IF ( NOREF(K) .NE. 0 ) THEN
            K1 = K + 1
            IF ( K1 .EQ. 5 ) K1 = 1
            K4 = K + 4
            IF ( NOTELF(K+1) .EQ. 20) THEN
               DO 5 L=1,NPIA
                  L1 = L + NPIA * ( K - 1 )
                  NOSD  = NOREF(K)
                  Q1A = ( 1.D0 - XA(L) ) * ( 1.D0 - 2.D0 * XA(L) )
                  Q2A = XA(L) * ( 2.D0 * XA(L) - 1.D0 )
                  Q3A = 4.D0 * XA(L) * ( 1.D0 - XA(L) )
                  RD = R(K) * Q1A + R(K1) * Q2A + R(K4) * Q3A
                  ZD = Z(K) * Q1A + Z(K1) * Q2A + Z(K4) * Q3A
                  ZN     = 0.
                  CALL SPUTTH('FLUX',NOSD,RD,ZD,ZN,NDSM,ARETEF(1,L1))
    5          CONTINUE
            END IF
            DO 7 L=1,NPIA
               L1 = L + NPIA * ( K - 1 )
               Q1A = ( 1.D0 - XA(L) ) * ( 1.D0 - 2.D0 * XA(L) )
               Q2A = XA(L) * ( 2.D0 * XA(L) - 1.D0 )
               Q3A = 4.D0 * XA(L) * ( 1.D0 - XA(L) )
               RR = R(K) * Q1A + R(K1) * Q2A + R(K4) * Q3A
               P1PA = 4.D0 * XA(L) - 3.D0
               P2PA = 4.D0 * XA(L) - 1.D0
               P3PA = 4.D0 - 8.D0 * XA(L)
               D1 = R(K) * P1PA + R(K1) * P2PA + R(K4) * P3PA
               D2 = Z(K) * P1PA + Z(K1) * P2PA + Z(K4) * P3PA
               D1 = D2PI * SQRT ( D1*D1 + D2*D2 )
               DO 6 N=1,NDSM
                  D = RR * D1 * POIDSA(L) * ARETEF(N,L1)
                  BE(N,K)   = BE(N,K)   + D * Q1A
                  BE(N,K1)  = BE(N,K1)  + D * Q2A
                  BE(N,K+4) = BE(N,K+4) + D * Q3A
    6          CONTINUE
    7       CONTINUE
         END IF
    8 CONTINUE
C
C     CONTRIBUTION DES DERIVEES DES DEPLACEMENTS PAR RAPPORT AU TEMPS
C     ---------------------------------------------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( IABS( NOTELM(1) ) .EQ. 20 ) THEN
         RD = F1(4)
         ZD = F2(4)
         LONG = 1
         ZN = 0.
         CALL SPUTTH('DEFO',NDSDE,RD,ZD,ZN,LONG,ALFA1)
         ALFA = ALFA1(1)
      END IF
C
      CALL AZEROD(8,16,1,TPFP)
      FFF(1) = ALFA
      FFF(2) = ALFA
      FFF(3) = ALFA*0.5D0
      FFF(4) = ALFA
C
      DO 10 L=1,NPI
         FF(1) = FFF(1) * POIDEL(L) / F1(L)
         DO 9 N=2,4
            FF(N) = FFF(N) * POIDEL(L)
    9    CONTINUE
C
         CALL AB0D(1,1,8,FF,POL(1,L),FP)
         CALL AB1D(1,2,8,FF(2),DP(1,1,L),FP)
         CALL TAB1D(8,1,8,POL(1,L),FP,TPFP)
         CALL AB0D(1,2,8,FF(3),DP(1,1,L),FP)
         CALL TAB1D(8,1,8,POL(1,L),FP,TPFP(1,9))
   10 CONTINUE
C
C           TPFP * D(DEPLACEMENTS)/DT
C
      DO 13 J=1,NBPOLY
         DO 12 N=1,NDSM
            D = BE(N,J)
            DO 11 L=1,16
C           REMISE PAR COMPOSANTES DE DUDT
               I = IP(L)
               D = D + TPFP(J,L) * DUDT(N,I)
   11       CONTINUE
            BE(N,J) = D
   12    CONTINUE
   13 CONTINUE
      END
