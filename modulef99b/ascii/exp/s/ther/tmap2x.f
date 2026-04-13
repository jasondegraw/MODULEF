      SUBROUTINE TMAP2X(NBPOLY,NPI,POIDS,POL,DPOL,ROT,NDSDE,R,Z,NOTELM,
     +                  AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL EFFECTIF DE LA MATRICE DE MASSE DE L ELEMENT TRIA AP2C
C ---
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : LES POIDS DE CETTE FORMULE D INTEGRATION
C POL    : VALEUR DES POLYNOMES DE BASE P1 LAGRANGE SUR LE RECTANGLE
C          UNITE AUX POINTS D'INTEGRATION
C           POL(I,  L)  = P(I) (XL)
C DPOL   : IDEM POUR LES DERIVEES DE CES POLYNOMES
C          DPOL(I,J,L)  =DP(J)/DX(I) (XL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PL GEORGE INRIA 1985
C ......................................................................
      DOUBLE PRECISION POL,DPOL,F1,F2,DFM1,POIDEL,DP,S,RO,
     +                 POIDS,D2PI
      DIMENSION POL(6,*),DPOL(2,6,*),R(*),Z(*),AE( *),POIDS(NPI),
     +          NOTELM(*),ROT(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(7),F2(7),DFM1(4,7),POIDEL(7),DP(2,6,7),
     +              NZW(752)
C
      IF ( INDICS .EQ. 0 ) THEN
C
C        CALCUL DE F1 , F2 , DFM1 , POIDEL , DP
C
         CALL T1AP2C(NBPOLY,NPI,POIDS,POL,DPOL,R,Z)
      END IF
C
      IF ( ABS( NOTELM(1) ) .EQ. 20 ) THEN
         RD = F1(1)
         ZD = F2(1)
         LONG   = 1
         N      = 0
         CALL SPUTTH('CAPA',NDSDE,RD,ZD,N,LONG,ROT(1))
      END IF
C
      N    = 0
      RO   = ROT(1)
      DO 3 J=1,NBPOLY
         DO 2 I=1,J
            S = 0.D0
            DO 1 L=1,NPI
               S = S + POIDEL(L) * POL(J,L) * POL(I,L)
    1       CONTINUE
            N     = N + 1
            AE(N) = S * RO
    2    CONTINUE
    3 CONTINUE
      END
