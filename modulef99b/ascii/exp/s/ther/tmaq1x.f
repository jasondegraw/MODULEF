      SUBROUTINE TMAQ1X(NBPOLY,NPI,POIDS,Q13,DQ13,ROT,NDSDE,R,Z,NOTELM,
     +                  AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL EFFECTIF DE LA MATRICE DE MASSE DE L ELEMENT QUAD AQ1C
C ---
C PARAMETRES D ENTREE : VOIR BROCHURE 95
C -------------------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : LES POIDS DE CETTE FORMULE D INTEGRATION
C Q13    : VALEUR DES POLYNOMES DE BASE Q1 LAGRANGE SUR LE RECTANGLE
C          UNITE AUX POINTS D'INTEGRATION
C           Q13(I,  L)  = P(I) (XL)
C DQ13   : IDEM POUR LES DERIVEES DE CES POLYNOMES
C          DQ13(I,J,L)  =DP(J)/DX(I) (XL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. ERHEL  SNCF  MAI 80
C ......................................................................
      DOUBLE PRECISION Q13,DQ13,F1,F2,DFM1,POIDEL,DP,S,RO,
     +                 POIDS,D2PI
      DIMENSION Q13(4,*),DQ13(2,4,*),R(*),Z(*),AE( *),POIDS(NPI),
     +          NOTELM(*),ROT(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              D2PI,F1(5),F2(5),DFM1(4,4),POIDEL(4),DP(2,4,4),
     +              NZW(894)
C
      IF ( INDICS .EQ. 0 ) THEN
C
C        CALCUL DE F1 , F2 , DFM1 , POIDEL, DP
C
         CALL T1AQ1C(NBPOLY,NPI,POIDS,Q13,DQ13,R,Z)
      END IF
C
      IF ( ABS(NOTELM(1) ) .EQ. 20) THEN
         RD = F1(5)
         ZD = F2(5)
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
               S = S + POIDEL(L) * Q13(J,L) * Q13(I,L)
    1       CONTINUE
            N     = N + 1
            AE(N) = S * RO
    2    CONTINUE
    3 CONTINUE
      END
