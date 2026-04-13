      SUBROUTINE EMAQ1X(NBPOLY,NPI,POIDS,Q13,DQ13,ROT,NDSDE,R,Z,NOTELM,
     +                 AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL EFFECTIF DE LA MATRICE DE MASSE DE L ELEMENT QUAD AQ1C
C --
C PARAMETRES : VOIR BROCHURE 95
C ----------
C NBPOLY : NBRE DE POLYNOMES
C NPI    : NBRE DE POINTS D INTEGRATION NUMERIQUE
C POIDS  : LES POIDS DE CETTE FORMULE D INTEGRATION
C Q13    : VALEUR DES POLYNOMES DE BASE Q1 LAGRANGE SUR LE RECT UNITE
C          AUX POINTS D INTEGRATION
C           Q13(I,  L)= P(I) (XL)
C DQ13   : IDEM POUR LES DERIVEES DE CES POLYNOMES
C          DQ13(I,J,L)=DP(J)/DX(I) (XL)
C ......................................................................
      DOUBLE PRECISION Q13(4,*),DQ13(2,4,*),AE(*),F1,F2,DFM1,POIDEL,
     +                 DP,S,SS,ROT,RD,ZD,POIDS(*),D2PI
      DIMENSION R(*),Z(*),NOTELM(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              NN2(2),IP(8),F1(5),F2(5),DFM1(4,4),DP(2,4,4),
     +              NN20(20),POIDEL(4),SS(10),NXX(846)
C
      IF(INDICS) 2 , 1 , 2
C
    1 CALL E1AQ1C(NBPOLY,NPI,POIDS,Q13,DQ13,R,Z)
C
C     F1 , F2 , DFM1 , POIDEL , IP , DP PRETS A L EMPLOI
C     --------------------------------------------------
    2 IF( IABS(NOTELM(1) ) .NE. 20) GOTO 6
      RD  =  F1(5)
      ZD  =  F2(5)
      LONG   = 1
      N      = 0
      CALL SPROTC(NDSDE,RD,ZD,N,LONG,LONG,ROT)
C
    6 N    = 0
      DO 3 J=1,NBPOLY
         DO 4 I=1,J
            S = 0.D0
            DO 5 L=1,NPI
               S = S + POIDEL(L) * Q13(J,L) * Q13(I,L)
    5       CONTINUE
            N     = N + 1
            SS(N) = S * ROT
    4    CONTINUE
    3 CONTINUE
C
C     PLONGER SS DANS AE
C     ------------------
      CALL PLMASD(NBPOLY,2,SS,IP,AE)
C
      END
