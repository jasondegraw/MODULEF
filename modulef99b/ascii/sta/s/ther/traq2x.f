      SUBROUTINE TRAQ2X(NBPOLY,NPI,POIDS,POL,DPOL,SURFAM,ARETEM,NOREF,
     +                 NDSDE,R,Z,NOTELM,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL EFFECTIF DE LA MATRICE DE RAIDEUR DE L ELEMENT QUAD AQ2C
C ---
C PARAMETRES D ENTREE :
C ---------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : LES NPI POIDS DE LA FORMULE D INTEGRATION
C POL    : VALEUR DES POLYNOMES DE BASE Q2 LAGRANGE SUR LE RECTANGLE
C          UNITE AUX POINTS D'INTEGRATION
C           POL(I,  L)= P(I) (XL)
C DPOL   : IDEM POUR LES DERIVEES DE CES POLYNOMES
C          DPOL(I,J,L)=DP(J)/DX(I) (XL)
C SURFAM : COEFFICIENTS DE LA MATRICE DE CONDUCTIVITE
C          SI NOTELM(1) > 0 MATERIAU ISOTROPE CONDUC = CONDUC(1) * IDENT
C ARETEM : COEFFICIENT D ECHANGE DE CHAQUE ARETE
C NOREF  : NO DE REFERENCE DE CHAQUE ARETE
C NDSDE  : NO DE SOUS-DOMAINE DE L ELEMENT
C R      : RAYON AUX 8 POINTS DE L ELEMENT COURANT
C Z      : COTE  AUX 8 POINTS DE L ELEMENT COURANT
C NOTELM  : NOTELM(1) OPTION DE TRAITEMENT DE LA SURFACE
C PARAMETRE RESULTAT :
C --------------------
C AE     : MATRICE DE RAIDEUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DOUBLE PRECISION POL,DPOL,F1,F2,DFM1,POIDEL,DP,AUX,D,TAUXI,
     +                 C,D2PI,CONDUC,POIDS,D1,D2,DAE,RR,POIDSA,XA,
     +                 P1A,P2A,P3A,P1PA,P2PA,P3PA
      DIMENSION POL(8,*),DPOL(2,8,*),R(*),Z(*),AE(*),NOTELM(*),
     +          SURFAM(*),ARETEM(*),NOREF(*),POIDS(*),POIDSA(3),XA(3)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(9),F2(9),DFM1(4,9),POIDEL(9),DP(2,8,9),
     +              CONDUC(3),DAE(36),C(3),TAUXI(8,2),NZW(488)
      DATA NPIA,POIDSA,XA/3, 0.277777777777D0,0.444444444444D0,
     +                       0.277777777777D0,0.1127015D0,0.5D0,
     +                       0.8872985D0/
C
      IF ( INDICS .EQ. 0 ) THEN
C
C         LE CALCUL DE F1,F2,DFM1,DELTA
C         -----------------------------
         CALL T1AQ2C(NBPOLY,NPI,POIDS,POL,DPOL,R,Z)
      END IF
C
C     CALCUL DANS TOUS LES CAS DE LA MATRICE DE CONDUCTIVITE CONDUC(3)
C     ----------------------------------------------------------------
      IF(IABS(NOTELM(1)) .EQ. 20 ) THEN
         RD     = F1(4)
         ZD     = F2(4)
         LONG   = 1
         IF ( NOTELM(1) .LE. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,RD,ZD,N,LONG,SURFAM(1))
      END IF
C
C      MATERIAU HOMOGENE ISOTROPE
C
      IF ( NOTELM(1) .GT. 0 ) THEN
         CONDUC(1) = SURFAM(1)
         CONDUC(2) = 0.D0
         CONDUC(3) = SURFAM(1)
      ELSE
C
C      MATERIAU ANISOTROPE
C
         DO 1 I=1,3
            CONDUC(I) = SURFAM(I)
    1    CONTINUE
      END IF
C
C     INITIALISATION DE LA MATRICE DAE A ZERO
C     --------------------------------------
      CALL AZEROD(1,1,36,DAE)
C
C     CONTRIBUTION DE LA SURFACE
C     --------------------------
      DO 3 L=1,NPI
         AUX=POIDEL(L)
         DO 2 I=1,3
            C(I) = CONDUC(I) * AUX
    2    CONTINUE
         CALL TABA9D(8,2,DP(1,1,L),C,DAE,TAUXI)
    3 CONTINUE
C
C     CONTRIBUTION DES ARETES A LA RAIDEUR
C     ------------------------------------
      DO 6 K=1,4
         IF ( NOREF(K) .NE. 0 ) THEN
            J  = K + 1
            IF ( J .EQ. 5 ) J = 1
            K4 = K + 4
C
            IF ( NOTELM(1+K) .EQ. 20 ) THEN
               DO 4 L=1,NPIA
                  L1 = L + NPIA * ( K - 1 )
                  P1A = ( 1.D0 - XA(L) ) * ( 1.D0 - 2.D0 * XA(L) )
                  P2A = XA(L) * ( 2.D0 * XA(L) - 1.D0 )
                  P3A = 4.D0 * XA(L) * ( 1.D0 - XA(L) )
                  RD = R(K) * P1A + R(J) * P2A + R(K4) * P3A
                  ZD = Z(K) * P1A + Z(J) * P2A + Z(K4) * P3A
                  LONG = 1
                  N    = 0
                  CALL SPUTTH('ECHA',NOREF(K),RD,ZD,N,LONG,ARETEM(L1))
    4          CONTINUE
            END IF
C
            DO 5 L=1,NPIA
               P1A = ( 1.D0 - XA(L) ) * ( 1.D0 - 2.D0 * XA(L) )
               P2A =   XA(L) * ( 2.D0 * XA(L) - 1.D0 )
               P3A = 4.D0 * ( 1.D0 - XA(L) ) * XA(L)
               RR = R(K) * P1A +  R(J) * P2A + R(K4) * P3A
               P1PA = 4.D0 * XA(L) - 3.D0
               P2PA = 4.D0 * XA(L) - 1.D0
               P3PA = 4.D0 - 8.D0 * XA(L)
               D1 = R(K) * P1PA +  R(J) * P2PA + R(K4) * P3PA
               D2 = Z(K) * P1PA +  Z(J) * P2PA + Z(K4) * P3PA
               D1 = D1 * D1 + D2 * D2
               D1 = D2PI * DSQRT(D1)
               L1 = L + NPIA * ( K - 1 )
               D  = D1 * RR *  POIDSA(L) * ARETEM(L1)
               IA = K * ( K + 1 ) / 2
               DAE(IA) = DAE(IA) + D * P1A * P1A
               IA = J * ( J + 1 ) / 2
               DAE(IA) = DAE(IA) + D * P2A * P2A
               IA = K4 * ( K4 + 1 ) / 2
               DAE(IA) = DAE(IA) + D * P3A * P3A
               IF ( K .LT. J ) THEN
                  IA = J * ( J - 1 ) / 2 + K
               ELSE
                  IA = K * ( K - 1 ) / 2 + J
               END IF
               DAE(IA) = DAE(IA) + D * P1A * P2A
               IF ( K .LT. K4 ) THEN
                  IA = K4 * ( K4 - 1 ) / 2 + K
               ELSE
                  IA = K * ( K - 1 ) / 2 + K4
               END IF
               DAE(IA) = DAE(IA) + D * P1A * P3A
               IF ( J .LT. K4 ) THEN
                  IA = K4 * ( K4 - 1 ) / 2 + J
               ELSE
                  IA = J * ( J - 1 ) / 2 + K4
               END IF
               DAE(IA) = DAE(IA) + D * P2A * P3A
    5       CONTINUE
         END IF
    6 CONTINUE
C
      DO 7 I=1,36
         AE(I) = DAE(I)
    7 CONTINUE
C
      END
