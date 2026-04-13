      SUBROUTINE TSAQ1X(NBPOLY,NPI,POIDS,Q13,DQ13,NOTELM,NOTELF,
     +                  SURFAM,ALFA,NOPTIO,DUDT,SURFAF,ARETEF,
     +                  R,Z,NDSDE,NOREF,NDSM,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES SECONDS MEMBRES DE L ELEMENT QUAD AQ1C
C ---   QUADRANGLE Q1-LAGRANGE ISOPARAMETRIQUE THERMIQUE
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : POIDS DE LA FORMULE D INTEGRATION SUR LE RECTANGLE
C Q13    : Q13(I,L) = PI(RL,ZL)
C DQ13   : DQ13(I,J,L) = DPJ / DXI (RL,ZL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. ERHEL  SNCF  MAI 80
C ......................................................................
      DOUBLE PRECISION Q13,DQ13,F1,F2,DFM1,D2PI,POIDEL,POIDSA,XA,
     +                 D,D1,RR,DP,CONDUC,FP,FFF,FF,TPFP
      DIMENSION SURFAM(*),DUDT(NDSM,*),SURFAF(NDSM,*),
     +          ARETEF(NDSM,2,*),BE(NDSM,*),IP(8),R(*),Z(*),Q13(4,*),
     +          DQ13(2,4,*),NOTELM(*),NOTELF(*),NOREF(*),POIDS(*),
     +          POIDSA(2),XA(2),ALFA1(2)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(5),F2(5),DFM1(4,4),POIDEL(4),DP(2,4,4),
     +              FP(4),FFF(4),FF(4),TPFP(4,8),NZX(806)
      DATA IP/1,3,5,7,2,4,6,8/
      DATA NPIA,POIDSA,XA/2,   0.5D0,           0.5D0,
     +                         0.211324865404D0,0.788675134593D0/
C
      IF ( INDICS .EQ. 0 ) THEN
C
C        CALCUL DE F1,F2,DFM1,DP
C
         CALL T1AQ1C(NBPOLY,NPI,POIDS,Q13,DQ13,R,Z)
      END IF
C
C     INITIALISATION DE BE
C     --------------------
      CALL AZEROR(NDSM,4,1,BE)
C
C     CONTRIBUTION DES CHALEURS SURFACIQUES
C     ------------------------------------
      IF ( NOTELF(1) .EQ. 20 ) THEN
         DO 1 L=1,NPI
            RD     = F1(L)
            ZD     = F2(L)
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('SOUR',NDSDE,RD,ZD,N,LONG,SURFAF(1,L))
    1    CONTINUE
      END IF
C
      DO 4 I=1,NBPOLY
         DO 3 N=1,NDSM
            D1 = 0.D0
            DO 2 L = 1,NPI
               D1 = D1 + POIDEL(L) * Q13(I,L) * SURFAF(N,L)
    2       CONTINUE
            BE(N,I) = BE(N,I) + D1
    3    CONTINUE
    4 CONTINUE
C
C     CONTRIBUTION DES CHALEURS SUR LES ARETES
C     ----------------------------------------
      DO 8 K=1,4
         IF ( NOREF(K) .NE. 0 ) THEN
            J  = K + 1
            IF ( J .EQ. 5 ) J = 1
            RR = R(K)
            D  = R(J)-RR
            D1 = Z(J)-Z(K)
            D1 = DSQRT(D*D+D1*D1)*D2PI
C
            IF ( NOTELF(1+K) .EQ. 20 ) THEN
               DO 5 L=1,NPIA
                  RD = ( 1. - XA(L) ) * RR + XA(L) * R(J)
                  ZD = ( 1. - XA(L) ) * Z(K) + XA(L) * Z(J)
                  LONG = NDSM
                  N    = 0
                CALL SPUTTH('FLUX',NOREF(K),RD,ZD,N,LONG,ARETEF(1,L,K))
    5          CONTINUE
            END IF
C
            DO 7 L=1,NPIA
               D = RR * (1-XA(L)) + R(J) * XA(L)
               DO 6 N=1,NDSM
                  D = D * D1 * ARETEF(N,L,K) * POIDSA(L)
                  BE(N,K) = BE(N,K) + D * ( 1 - XA(L) )
                  BE(N,J) = BE(N,J) + D * XA(L)
    6          CONTINUE
    7       CONTINUE
         END IF
    8 CONTINUE
C
C     CONTRIBUTION DES DERIVEES DES DEPLACEMENTS PAR RAPPORT AU TEMPS
C     ---------------------------------------------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( IABS( NOTELM(1) ) .EQ. 20 ) THEN
         RD = F1(5)
         ZD = F2(5)
         LONG = 1
         N = 0
         CALL SPUTTH('DEFO',NDSDE,RD,ZD,N,LONG,ALFA1)
         ALFA = ALFA1(1)
      END IF
C
      CALL AZEROD(4,8,1,TPFP)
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
         CALL AB0D(1,1,4,FF,Q13(1,L),FP)
         CALL AB1D(1,2,4,FF(2),DP(1,1,L),FP)
         CALL TAB1D(4,1,4,Q13(1,L),FP,TPFP)
         CALL AB0D(1,2,4,FF(3),DP(1,1,L),FP)
         CALL TAB1D(4,1,4,Q13(1,L),FP,TPFP(1,5))
   10 CONTINUE
C
C           TPFP * D(DEPLACEMENTS)/DT
C
      DO 13 J=1,NBPOLY
         DO 12 N=1,NDSM
            D = BE(N,J)
            DO 11 L=1,8
C
C           REMISE PAR COMPOSANTES DE DUDT
C
               I = IP(L)
               D = D + TPFP(J,L) * DUDT(N,I)
   11       CONTINUE
            BE(N,J) = D
   12    CONTINUE
   13 CONTINUE
      END
