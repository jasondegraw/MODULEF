      SUBROUTINE T1AP1D(NBPOLY,NPI,POIDS,POL,DPOL,R,Z)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER D2PI = 2 * PI
C -----          F1,F2= COORDONNEES DES POINTS D INTEGRATION
C                       NUMERIQUES DE L ELEMENT COURANT
C                DFM1 = (DF) -1 AUX POINTS D INTEGRATION
C                DP   = DERIVEES DES POLYNOMES AUX POINTS D INTEGRATION
C                POIDEL PRODUIT DU POIDS PAR DELTA PAR D2PI PAR R
C                       AUX POINTS D INTEGRATION NUMERIQUE
C PARAMETRES D ENTREE :
C ---------------------
C NBPOLY : NBRE DE POLYNOMES DE BASE
C NPI    : NBRE DE POINTS D INTEGRATION SUR L ELEMENT
C POIDS  : VALEUR DES NPI POIDS
C POL    : POL(I,J) = VALEUR DE PI(POINT J D INTEGRATION)
C DPOL   : DPOL(I,J,L) = DERIVEE DPJ/DXI(POINT L)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DOUBLE PRECISION POIDS,POL,DPOL,POIDEL,RR,ZZ,DF1,DF2,DF3,DF4,
     +                 F1,F2,D,DFM1,DP,D2PI,D2PIS
      DIMENSION POL(NBPOLY,NPI),DPOL(2,NBPOLY,NPI),R(NBPOLY),
     +          Z(NBPOLY),POIDS(NPI)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(4),F2(4),DFM1(4,3),POIDEL(3),DP(2,3,3),
     +              NZW(936)
      DATA D2PIS/ 6.2831853071795862D0 /
C
      D2PI = D2PIS
C     -----     F1,F2,DFM1,DELTA    -----
      DO 2 L=1,NPI
         RR  = 0.D0
         ZZ  = 0.D0
         DF1 = 0.D0
         DF2 = 0.D0
         DF3 = 0.D0
         DF4 = 0.D0
         DO 3 I=1,NBPOLY
            RR  = RR + POL(I,L) * R(I)
            ZZ  = ZZ + POL(I,L) * Z(I)
            DF1 = DF1 + DPOL(1,I,L) * R(I)
            DF2 = DF2 + DPOL(2,I,L) * R(I)
            DF3 = DF3 + DPOL(1,I,L) * Z(I)
            DF4 = DF4 + DPOL(2,I,L) * Z(I)
    3    CONTINUE
         F1(L) = RR
         F2(L) = ZZ
         D     = DF1 * DF4 - DF2 * DF3
         DFM1(1,L) = DF4 / D
         DFM1(2,L) =-DF2 / D
         DFM1(3,L) =-DF3 / D
         DFM1(4,L) = DF1 / D
         POIDEL(L) = DABS(D) * POIDS(L) * RR * D2PI
C
C           DP = DF-1 * DP SUR R UNITE
C
         DO 4 I=1,NBPOLY
            DP(1,I,L) = DFM1(1,L) * DPOL(1,I,L) +
     +                  DFM1(3,L) * DPOL(2,I,L)
            DP(2,I,L) = DFM1(2,L) * DPOL(1,I,L) +
     +                  DFM1(4,L) * DPOL(2,I,L)
    4    CONTINUE
    2 CONTINUE
C
C     COORDONNEES DU BARYCENTRE DE L'ELEMENT COURANT
C
      RR  = 0
      ZZ  = 0
      L   = NPI + 1
      DO 5 I=1,NBPOLY
         RR = RR + R(I)
         ZZ = ZZ + Z(I)
    5 CONTINUE
      F1(L) = RR/3.D0
      F2(L) = ZZ/3.D0
      INDICS = 1
      END
