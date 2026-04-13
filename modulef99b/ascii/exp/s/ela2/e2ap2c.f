      SUBROUTINE E2AP2C(NBPOLY,NPI,POIDS,P26,DP26,R,Z)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULER D2PI = 2 * PI
C ---            IP     PASSAGE DES D.L. PAR COMPOSANTE AUX NOEUDS
C                F1,F2= COORDONNEES DES POINTS D INTEGRATION
C                       NUMERIQUES DE L ELEMENT COURANT
C                DFM1 = (DF) -1 AUX POINTS D INTEGRATION
C                DP   = DERIVEES DES POLYNOMES AUX POINTS D INTEGRATION
C                POIDEL : PRODUIT DU POIDS PAR DELTA PAR R
C                         AUX POINTS D'INTEGRATION
C PARAMETRES D ENTREE :
C ---------------------
C NBPOLY : NBRE DE POLYNOMES DE BASE
C NPI    : NBRE DE POINTS D INTEGRATION SUR L ELEMENT
C POIDS  : VALEUR DES NPI POIDS
C P26    : P26(I,J)=VALEUR DE PI(POINT J D INTEGRATION)
C DP26   : DP26(I,J,L)=DERIVEE DPJ/DXI(POINT L)
C R      : RAYON DES 6 POINTS DE L ELEMENT
C Z      : COTE DES 6 POINTS DE L ELEMENT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL.GEORGE INRIA 1984   F. BAY
C ......................................................................
      DOUBLE PRECISION POIDS,POIDEL,RR,ZZ,DF1,DF2,DF3,DF4,
     +                 F1,F2,D,DFM1,DP,D2PI,E,D2PIS,P26,DP26
      DIMENSION POIDS(NPI),R(*),Z(*),P26(6,*),DP26(2,6,*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              F1(7),F2(7),DFM1(4,7),DP(2,6,7),POIDEL(7),
     +              E(10),IP(12),D2PI,NXX(720)
      DATA D2PIS/ 6.2831853071795862D0 /
C
      D2PI = D2PIS
C
C     IP(I) = POSITION DU I-EME D.L. PAR COMPOSANTE DANS L ORDRE
C             NOEUD PAR NOEUD
C
      IP( 1) = 1
      IP(12) = 12
      J      = 1
      I2     = 2 * NBPOLY - 2
      DO 1 I = 2,I2,2
         IP(J+NBPOLY) = I
         J = J + 1
         IP(J) = I + 1
    1 CONTINUE
C
C      F1,DFM1,DELTA
C
      DO 2 L=1,NPI
         RR = 0.D0
         ZZ = 0.D0
         DF1= 0.D0
         DF2= 0.D0
         DF3= 0.D0
         DF4= 0.D0
         DO 3 I=1,NBPOLY
            RR  = RR + P26(I,L) * R(I)
            ZZ  = ZZ + P26(I,L) * Z(I)
            DF1 = DF1 + DP26(1,I,L) * R(I)
            DF2 = DF2 + DP26(2,I,L) * R(I)
            DF3 = DF3 + DP26(1,I,L) * Z(I)
            DF4 = DF4 + DP26(2,I,L) * Z(I)
    3    CONTINUE
         F1(L) = RR
         F2(L) = ZZ
         D     = DF1 * DF4 - DF2 * DF3
         DFM1(1,L) = DF4 / D
         DFM1(2,L) =-DF2 / D
         DFM1(3,L) =-DF3 / D
         DFM1(4,L) = DF1 / D
         POIDEL(L) = DABS(D) * POIDS(L) * D2PI * RR
C
C        DP = DF-1 * DP SUR T UNITE
C
         DO 4 I=1,NBPOLY
            DP(1,I,L) = DFM1(1,L) * DP26(1,I,L) +
     +                  DFM1(3,L) * DP26(2,I,L)
            DP(2,I,L) = DFM1(2,L) * DP26(1,I,L) +
     +                  DFM1(4,L) * DP26(2,I,L)
    4    CONTINUE
    2 CONTINUE
C
C     COORDONNEES DU BARYCENTRE DE L'ELEMENT COURANT
C     F1(1) ET F2(1)
      INDICS = 1
      END
