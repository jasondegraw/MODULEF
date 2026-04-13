      SUBROUTINE EMAQ2X(NBPOLY,NPI,POIDS,P25,DP25,ROT,NDSDE,R,Z,NOTELM,
     +                  AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL EFFECTIF DE LA MATRICE DE MASSE DE L ELEMENT QUAD AQ2C
C  ---    VOIR EMAQ2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1985
C ......................................................................
      DOUBLE PRECISION AE(*),F1,F2,DFM1,POIDEL,DP,
     +                 S,SS,ROT,RD,ZD,POIDS(*),D2PI,P25(8,*),DP25(2,8,*)
      DIMENSION R(*),Z(*),NOTELM(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              NN2(2),IP(16),F1(9),F2(9),DFM1(4,9),DP(2,8,9),
     +              NN20(20),POIDEL(9),SS(36),NXX(496)
C
      IF(INDICS) 2 , 1 , 2
C
    1 CALL E2AQ2C(NBPOLY,NPI,POIDS,P25,DP25,R,Z)
C
C     F1 , F2 , DFM1 , POIDEL , IP , DP PRETS A L EMPLOI
C     --------------------------------------------------
    2 IF( IABS(NOTELM(1) ) .NE. 20) GOTO 6
      RD  =  F1(5)
      ZD  =  F2(5)
      LONG   = 1
      ZN      = 0
      CALL SPROTC(NDSDE,RD,ZD,ZN,LONG,LONG,ROT)
C
    6 N    = 0
      DO 3 J=1,NBPOLY
         DO 4 I=1,J
            S = 0.D0
            DO 5 L=1,NPI
               S = S + POIDEL(L) * P25(J,L) * P25(I,L)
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
