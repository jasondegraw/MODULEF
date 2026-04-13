      SUBROUTINE ESAQ1X(NBPOLY,NPI,POIDS,Q13,DQ13,NOTELM,NOTELF,
     +                  SURFAM,NOPTIO,TETA,SURFAF,SIG0,ARETEF,
     +                  R,Z,NDSDE,NOREF,NDSM,BE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES SECONDS MEMBRES DE L ELEMENT QUAD AQ1C
C ---   QUADRANGLE Q1 AXISYMETRIQUE ISOPARAMETRIQUE THERMO-ELASTIQUE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C -------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE SUR LE RECTANGLE
C POIDS  : POIDS DE LA FORMULE D INTEGRATION SUR LE RECTANGLE
C Q13    : Q13(I,L) = PI(RL,ZL)
C DQ13   : DQ13(I,J,L) = DPJ / DXI (RL,ZL)
C PARAMETRE RESULTAT :
C ------------------
C BE     : BE(NDSM,8) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C ......................................................................
      DOUBLE PRECISION SURFAM(*),ALF,TETA(NDSM,*),Q13(4,*),DQ13(2,4,*),
     +                 BE(NDSM,*),SURFAF(NDSM,2,*),ARETEF(NDSM,2,*),
     +                 D1,RR,F1,F2,DFM1,POIDEL,D2PI,POIDSA(2),XA(2),
     +                 A,G1,G2,G4,DP,ELAS,D,POIDS(*),RD,ZD,AUXI,
     +                 SIG0(NDSM,4,*)
      DIMENSION NOTELM(*),NOTELF(*),NOREF(*),R(*),Z(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,D2PI,
     +              IP(8),F1(5),F2(5),DFM1(4,4),DP(2,4,4),ELAS(10),
     +              POIDEL(4),A(4),G1(8),G2(8),G4(8,4),NXZ(762)
      DATA NPIA,POIDSA,XA/2, 0.5D0,0.5D0,
     +                       0.211324865404D0,0.788675134593D0/
C
C     CALCUL DE F1,F2,FFM1,DP
C     -----------------------
      IF(INDICS) 2,1,2
    1 CALL E1AQ1C(NBPOLY,NPI,POIDS,Q13,DQ13,R,Z)
C
C     INITIALISATION DE BE
C
    2 CALL AZEROD(NDSM,8,1,BE)
C
C     CONTRIBUTION DES EFFORTS SURFACIQUES
C     ------------------------------------
C
      IF ( NOTELF(1) .NE. 20 ) GO TO 6
      DO 5 L=1,NPI
         RD     = F1(L)
         ZD     = F2(L)
         N      = 0
         NCOMP  = 2
         CALL SPEFOO(NDSDE,RD,ZD,N,NDSM,NCOMP,SURFAF(1,1,L))
    5 CONTINUE
    6 CONTINUE
C
      DO 10 I=1,NBPOLY
         DO 9 J=1,2
            I1 = IP(I + NBPOLY * (J-1))
            DO 8 N=1,NDSM
               D1 = 0.D0
               DO 7 L = 1,NPI
                  D1 = D1 + POIDEL(L) * Q13(I,L) *SURFAF(N,J,L)
    7          CONTINUE
               BE(N,I1) = BE(N,I1) + D1
    8       CONTINUE
    9    CONTINUE
   10 CONTINUE
C
C     CONTRIBUTIONS DES EFFORTS SUR LES ARETES
C     ----------------------------------------
      DO 16 K=1,4
         IF ( NOREF(K) ) 11,16,11
   11    K1=K+1
         IF(K1.EQ.5) K1=1
         D = R(K1)-R(K)
         D1= Z(K1)-Z(K)
         D1= D2PI*DSQRT(D*D+D1*D1)
         IF ( NOTELF(K+1) .NE. 20) GO TO 12
         DO 121 L=1,NPIA
            RR = R(K) * (1-XA(L)) + R(K1) * XA(L)
            L1 = L+NPIA*(K-1)
            NOSD  = NOREF(K)
            RD = RR
            ZD = Z(K) * (1-XA(L)) + Z(K1) * XA(L)
            NCOMP  = 2
            N      = 0
            CALL SPEFOF(NOSD,RD,ZD,N,NDSM,NCOMP,ARETEF(1,1,L1))
  121 CONTINUE
   12 CONTINUE
      DO 15 L=1,NPIA
         RR = R(K) * (1-XA(L)) + R(K1) * XA(L)
         L1 = L+NPIA*(K-1)
         DO 14 J=1,2
            I=IP(K+(J-1)*NBPOLY)
            I1=IP(K1+(J-1)*NBPOLY)
            DO 13 N=1,NDSM
               D = RR * D1 * POIDSA(L) * ARETEF(N,J,L1)
               BE(N,I) = BE(N,I) + D*(1-XA(L))
               BE(N,I1) = BE(N,I1) + D*XA(L)
   13       CONTINUE
   14    CONTINUE
   15 CONTINUE
   16 CONTINUE
C
C     CONTRIBUTIONS DES CONTRAINTES INITIALES
C     ---------------------------------------
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .EQ. 2 ) GO TO 22
      IF ( NOTELF(1) .NE. 20 ) GO TO 18
      DO 17 L=1,NPI
         RD     = F1(L)
         ZD     = F2(L)
         N      = 0
         NCOMP  = 4
         CALL SPSIGM(NDSDE,RD,ZD,N,NDSM,NCOMP,SIG0(1,1,L))
   17 CONTINUE
C
   18 CONTINUE
      DO 21 L=1,NPI
         D1 = POIDEL(L)
         D  = D1 / F1(L)
         DO 20 N=1,NDSM
            A(1) = SIG0(N,3,L) * D
            A(2) = SIG0(N,2,L) * D1
            A(3) = SIG0(N,4,L) * D1
            A(4) = SIG0(N,1,L) * D1
C
C           TP * A(1) + TDP * A(2 ET 3) => G1(1,6)
C
            CALL TAB0D(NBPOLY,1,1,Q13(1,L),A(1),G1)
            CALL TAB1D(NBPOLY,2,1,DP(1,1,L),A(2),G1)
C
C           TDP * A(3 ET 4)
C
            CALL TAB0D(NBPOLY,2,1,DP(1,1,L),A(3),G1(5))
            DO 19 I=1,8
               J = IP(I)
               BE(N,J) = BE(N,J) - G1(I)
   19       CONTINUE
   20    CONTINUE
   21 CONTINUE
C
C     CONTRIBUTIONS DES CONTRAINTES THERMIQUES
C     ----------------------------------------
C     CALCUL DANS TOUS LES CAS DE LA MATRICE D ELASTICITE E(10)
C
   22 CONTINUE
      IF ( NOPTIO .EQ. 4 ) RETURN
      IF ( INDICA .NE. 0 ) GO TO 25
C
C      APPEL DU SP SPELAS MODIFIANT SURFAM
C
      IF ( IABS( NOTELM(1) ) .NE. 20 ) GO TO 24
      N      = 0
      RD     = F1(5)
      ZD     = F2(5)
      NCOMP  = 1
      LONG = 2
      IF ( NOTELM(1) .EQ. - 20) LONG = 10
      CALL SPELAS(NDSDE,RD,ZD,N,LONG,NCOMP,SURFAM(1))
C
   24 CALL E72AXY(NOTELM(1),SURFAM,ELAS)
      INDICA = 1
C
   25 CONTINUE
      IF(INDICP .NE. 0) GO TO 29
      ALF = SURFAM(11)
      IF ( IABS( NOTELM(1) ) .NE. 20 ) GO TO 27
      RD = F1(5)
      ZD = F2(5)
      N      = 0
      LONG   = 1
      CALL SPDILA(NDSDE,RD,ZD,N,LONG,LONG,ALF)
   27 CONTINUE
      INDICP = 1
C
   29 CONTINUE
      A(1) = ALF*ELAS(4) + ALF*ELAS(5) + ALF*ELAS(6)
      A(2) = ALF*ELAS(2) + ALF*ELAS(3) + ALF*ELAS(5)
      A(3) = ALF*ELAS(7) + ALF*ELAS(8) + ALF*ELAS(9)
      A(4) = ALF*ELAS(1) + ALF*ELAS(2) + ALF*ELAS(4)
C
   30 CALL AZEROD(4,8,1,G4)
C
      DO 32 L=1,NPI
         D    = POIDEL(L)
         DO 31 I=2,4
            G1(I) = D * A(I)
   31    CONTINUE
         D = D/F1(L)
         G1(1) = D * A(1)
C
C     TP * G1(1) + TDP * (G1(2),G1(3))
C
         CALL TAB0D(NBPOLY,1,1,Q13(1,L),G1(1),G2)
         CALL TAB1D(NBPOLY,2,1,DP(1,1,L),G1(2),G2)
C
C           TDP * (G1(2),G1(4))
C
         CALL TAB0D(NBPOLY,2,1,DP(1,1,L),G1(3),G2(5))
C        G2 * P
         CALL AB1D(8,1,NBPOLY,G2,Q13(1,L),G4)
   32 CONTINUE
C
C     TETA * G4  => BE = BE + G4(IP)
C
      DO 35 I=1,8
         L = IP(I)
         DO 34 N=1,NDSM
            D = 0.D0
            DO 33 J=1,NBPOLY
               D = D + TETA(N,J) * G4(I,J)
   33       CONTINUE
            BE(N,L) = BE(N,L) + D
   34    CONTINUE
   35 CONTINUE
C
      END
