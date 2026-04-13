      SUBROUTINE EMAP2X(NBPOLY,NPI,POIDS,P26,DP26,ROT,NDSDE,R,Z,NOTELM,
     +                  AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL EFFECTIF DE LA MATRICE DE MASSE DE L ELEMENT TRIA AP2C
C  ---    VOIR EMAP2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1984   F. BAY
C ......................................................................
      DOUBLE PRECISION AE(*),F1,F2,DFM1,POIDEL,DP,
     +                 S,SS,ROT,RD,ZD,POIDS(*),D2PI,P26(6,*),DP26(2,6,*)
      DIMENSION R(*),Z(*),NOTELM(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              F1(7),F2(7),DFM1(4,7),DP(2,6,7),POIDEL(7),
     +              NN20(20),IP(12),NN2(2),SS(21),NXX(678)
C
      IF(INDICS) 2 , 1 , 2
C
    1 CALL E2AP2C(NBPOLY,NPI,POIDS,P26,DP26,R,Z)
C
C     F1 , F2 , DFM1 , POIDEL , IP , DP PRETS A L EMPLOI
C     --------------------------------------------------
    2 IF( IABS(NOTELM(1) ) .NE. 20) GOTO 6
      RD  =  F1(1)
      ZD  =  F2(1)
      LONG   = 1
      ZN      = 0
      CALL SPROTC(NDSDE,RD,ZD,ZN,LONG,LONG,ROT)
C
    6 N    = 0
      DO 3 J=1,NBPOLY
         DO 4 I=1,J
            S = 0.D0
            DO 5 L=1,NPI
               S = S + POIDEL(L) * P26(J,L) * P26(I,L)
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
