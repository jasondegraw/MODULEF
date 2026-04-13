      SUBROUTINE TRAP1X(NBPOLY,NPI,POIDS,POL,DPOL,SURFAM,ARETEM,NOREF,
     +                 NDSDE,R,Z,NOTELM,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL EFFECTIF DE LA MATRICE DE RAIDEUR DE L ELEMENT TRIA AP1D
C ---
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : LES NPI POIDS DE LA FORMULE D INTEGRATION
C POL    : VALEUR DES POLYNOMES DE BASE P1 LAGRANGE SUR LE RECTANGLE
C          UNITE AUX POINTS D'INTEGRATION
C           POL(I,  L)= P(I) (XL)
C DPOL   : IDEM POUR LES DERIVEES DE CES POLYNOMES
C          DPOL(I,J,L)=DP(J)/DX(I) (XL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DOUBLE PRECISION POL,DPOL,F1,F2,DFM1,POIDEL,DP,AUX,D,TAUXI,
     +                 C,D2PI,CONDUC,POIDS,D1,DAE,RR,XA,POIDSA
      DIMENSION POL(3,*),DPOL(2,3,*),R(*),Z(*),AE(*),NOTELM(*),
     +          SURFAM(*),ARETEM(*),NOREF(*),POIDS(*),POIDSA(2),XA(2)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(4),F2(4),DFM1(4,3),POIDEL(3),DP(2,3,3),
     +              CONDUC(3),DAE(6),C(3),TAUXI(3,2),NZW(900)
      DATA NPIA,POIDSA,XA/2,   0.5D0,           0.5D0,
     +                         0.211324865404D0,0.788675134593D0/
C
      IF ( INDICS .EQ. 0 ) THEN
C
C        LE CALCUL DE F1,F2,DFM1,DELTA
C        -----------------------------
         CALL T1AP1D(NBPOLY,NPI,POIDS,POL,DPOL,R,Z)
      END IF
C
C     CALCUL DANS TOUS LES CAS DE LA MATRICE DE CONDUCTIVITE CONDUC(3)
C     ----------------------------------------------------------------
      IF ( ABS(NOTELM(1)) .EQ. 20 ) THEN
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
      CALL AZEROD(1,1,6,DAE)
C
C     CONTRIBUTION DE LA SURFACE
C     --------------------------
      DO 3 L=1,NPI
         AUX = POIDEL(L)
         DO 2 I=1,3
            C(I) = CONDUC(I) * AUX
    2    CONTINUE
         CALL TABA9D(3,2,DP(1,1,L),C,DAE,TAUXI)
    3 CONTINUE
C
C     CONTRIBUTION DES ARETES A LA RAIDEUR
C     ------------------------------------
      DO 6 K=1,3
         IF ( NOREF(K) .NE. 0 ) THEN
            J  = K + 1
            IF ( J .EQ. 4 ) J = 1
            RR = R(K)
            D  = R(J)-RR
            D1 = Z(J)-Z(K)
            D1 = DSQRT(D*D+D1*D1)*D2PI
C
            IF ( NOTELM(1+K) .EQ. 20 ) THEN
               DO 4 L=1,NPIA
                  L1 = L + NPIA * ( K - 1 )
                  RD = R(K) * ( 1. - XA(L) ) + R(J) * XA(L)
                  ZD = Z(K) * ( 1. - XA(L) ) + Z(J) * XA(L)
                  LONG = 1
                  N    = 0
                  CALL SPUTTH('ECHA',NOREF(K),RD,ZD,N,LONG,ARETEM(L1))
    4          CONTINUE
            END IF
C
            DO 5 L=1,NPIA
               RR = ( 1. - XA(L) ) * R(K) + XA(L) * R(J)
               L1 = L + ( K - 1 ) * NPIA
               D  = D1 * RR *  POIDSA(L) * ARETEM(L1)
               IA = K * ( K + 1 ) / 2
            DAE(IA) = DAE(IA) + D * ( 1. - XA(L) ) * ( 1. - XA(L) )
               IA = J * ( J + 1 ) / 2
            DAE(IA) = DAE(IA) + D * XA(L) * XA(L)
               IF ( K .LT. J ) THEN
                  IA = J * ( J - 1 ) / 2 + K
               ELSE
                  IA = K * ( K - 1 ) / 2 + J
               END IF
            DAE(IA) = DAE(IA) + D * XA(L) * ( 1. -XA(L) )
    5       CONTINUE
         END IF
    6 CONTINUE
C
      DO 7 I=1,6
         AE(I) = DAE(I)
    7 CONTINUE
      END
