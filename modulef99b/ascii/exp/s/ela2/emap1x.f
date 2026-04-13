      SUBROUTINE EMAP1X(NBPOLY,NPI,POIDS,P13,DP13,ROT,NDSDE,R,Z,NOTELM,
     +                 AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL EFFECTIF DE LA MATRICE DE MASSE DE L ELEMENT TRIA AP1D
C  ---    VOIR EMAP1D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  INRIA 1984
C ......................................................................
      DOUBLE PRECISION P13(3,*),DP13(2,3,*),AE(*),F1,F2,DFM1,POIDEL,
     +                 DP,S,SS,ROT,RD,ZD,POIDS(*),D2PI
      DIMENSION R(*),Z(*),NOTELM(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              NN2(2),IP(6),F1(4),F2(4),DFM1(4,4),DP(2,3,3),
     +              NN20(20),POIDEL(3),SS(6),NXX(890)
C
      IF(INDICS) 2 , 1 , 2
C
    1 CALL E1AP1D(NBPOLY,NPI,POIDS,P13,DP13,R,Z)
C
C     F1 , F2 , DFM1 , POIDEL , IP , DP PRETS A L EMPLOI
C     --------------------------------------------------
    2 IF( IABS(NOTELM(1) ) .NE. 20) GOTO 6
      RD  =  F1(1)
      ZD  =  F2(1)
      LONG   = 1
      N      = 0
      CALL SPROTC(NDSDE,RD,ZD,N,LONG,LONG,ROT)
C
    6 N    = 0
      DO 3 J=1,NBPOLY
         DO 4 I=1,J
            S = 0.D0
            DO 5 L=1,NPI
               S = S + POIDEL(L) * P13(J,L) * P13(I,L)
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
