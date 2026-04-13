      SUBROUTINE TRAQ1X(NBPOLY,NPI,POIDS,Q13,DQ13,SURFAM,ARETEM,NOREF,
     +                 NDSDE,R,Z,NOTELM,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL EFFECTIF DE LA MATRICE DE RAIDEUR DE L ELEMENT QUAD AQ1C
C  ---
C  PARAMETRES D ENTREE : VOIR BROCHURE 95
C  -------------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : J. ERHEL  SNCF  MAI 80
C  ...................................................................
      DOUBLE PRECISION Q13,DQ13,F1,F2,DFM1,POIDEL,DP,AUX,D,TAUXI,
     +                 C,D2PI,CONDUC,POIDS,COEFEC,D1,DAE,RR,POIDSA,XA
      DIMENSION Q13(4,*),DQ13(2,4,*),R(*),Z(*),AE(*),NOTELM(*),
     +          SURFAM(*),ARETEM(*),NOREF(*),POIDS(*),POIDSA(2),XA(2)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(5),F2(5),DFM1(4,4),POIDEL(4),DP(2,4,4),
     +              CONDUC(3),DAE(10),C(3),TAUXI(4,2),NZW(846)
      DATA NPIA,POIDSA,XA/2,   0.5D0,           0.5D0,
     +                         0.211324865404D0,0.788675134593D0/
C
      IF ( INDICS .EQ. 0 ) THEN
C
C         LE CALCUL DE F1,F2,DFM1,DELTA
C         -----------------------------
          CALL T1AQ1C(NBPOLY,NPI,POIDS,Q13,DQ13,R,Z)
      END IF
C
C     CALCUL DANS TOUS LES CAS DE LA MATRICE DE CONDUCTIVITE CONDUC(3)
C     ----------------------------------------------------------------
      IF ( IABS(NOTELM(1) ) .EQ. 20 ) THEN
         RD     = F1(5)
         ZD     = F2(5)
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
      CALL AZEROD(1,1,21,DAE)
C
C     CONTRIBUTION DE LA SURFACE
C     --------------------------
      DO 3 L=1,NPI
         AUX = POIDEL(L)
         DO 2 I=1,3
            C(I) = CONDUC(I) * AUX
    2    CONTINUE
         CALL TABA9D(4,2,DP(1,1,L),C,DAE,TAUXI)
    3 CONTINUE
C
C     CONTRIBUTION DES ARETES A LA RAIDEUR
C     ------------------------------------
      DO 6 K=1,4
         IF ( NOREF(K) .NE. 0 ) THEN
            J  = K + 1
            IF ( J .EQ. 5 ) J = 1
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
      DO 7 I=1,10
         AE(I) = DAE(I)
    7 CONTINUE
      END
