      SUBROUTINE ERAP2X(NBPOLY,NPI,POIDS,P26,DP26,SURFAM,NDSDE,
     +                 R,Z,NOTELM,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL EFFECTIF DE LA MATRICE DE RAIDEUR DE L ELEMENT TRIA AP2C
C  ---   VOIR ERAP2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL. GEORGE  INRIA 1984    F. BAY
C  ...................................................................
      DOUBLE PRECISION AE(*),F1,F2,DFM1,POIDEL,DP,
     +                 AUX,D,RD,ZD,A11,A12,A13,A22,A23,A33,G2,G1,G3,G4,
     +                 G5,ELAS,POIDS(*),SURFAM(*),P26(6,*),DP26(2,6,*)
      DIMENSION R(*),Z(*),NOTELM(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              F1(7),F2(7),DFM1(4,7),DP(2,6,7),POIDEL(7),ELAS(10)
     +              ,IP(12),NN2(2),A11(1),A12(2),A13(2),A22(2,2),
     +              A23(2,2),A33(3),G1(6,6),G2(6),G3(6,2),G5(2,6),
     +              G4(6,2),NXX(532)
C
      IF(INDICS) 2 , 1 , 2
C
    1 CALL E2AP2C(NBPOLY,NPI,POIDS,P26,DP26,R,Z)
C
C      APPEL DU SP SPELAS MODIFIANT SURFAM
C
    2 IF ( INDICA .NE. 0 ) GO TO 4
      IF ( IABS(NOTELM(1) ) .NE. 20 ) GO TO 3
      ZN     = 0
      NCOMP  = 1
      RD     = F1(1)
      ZD     = F2(1)
      LONG = 2
      IF ( NOTELM(1) .EQ. - 20) LONG = 10
      CALL SPELAS(NDSDE,RD,ZD,ZN,LONG,NCOMP,SURFAM(1))
C
    3 CALL E72AXY(NOTELM(1),SURFAM,ELAS)
      INDICA = 1
    4 CONTINUE
C
C     INITIALISATION DE AE
C     --------------------
       CALL AZEROD(1,1,78,AE)
C
C     CONSTRUCTION DES MATRICES   (A11 , A12 , A13)
C     -------------------------   (      A22 , A23)  =  (TD * E * D)
C                                 (            A33)
      DO 5 L=1,NPI
         AUX      = POIDEL(L) / F1(L)
         A11(1)   = AUX * ELAS(6) / F1(L)
         A12(1)   = AUX * ELAS(5)
         A12(2)   = AUX * ELAS(9)
         A13(1)   = AUX * ELAS(9)
         A13(2)   = AUX * ELAS(4)
         AUX      = POIDEL(L)
         A22(1,1) = AUX * ELAS(3)
         A22(2,1) = AUX * ELAS(8)
         A22(1,2) = A22(2,1)
         A22(2,2) = AUX * ELAS(10)
         A23(1,1) = A22(2,1)
         A23(2,1) = A22(2,2)
         A23(1,2) = AUX * ELAS(2)
         A23(2,2) = AUX * ELAS(7)
         A33(1)   = A22(2,2)
         A33(2)   = A23(2,2)
         A33(3)   = AUX * ELAS(1)
C
C        CALCUL DE G1
C        ------------
         CALL AB0D(1,1,NBPOLY,A11,P26(1,L),G2)
         CALL AB1D(1,2,NBPOLY,A12,DP(1,1,L),G2)
C
         CALL TAB0D(NBPOLY,1,NBPOLY,P26(1,L),G2,G1)
C
         CALL TAB0D(2,1,NBPOLY,A12,P26(1,L),G5)
         CALL AB1D(2,2,NBPOLY,A22,DP(1,1,L),G5)
C
         CALL TAB1D(NBPOLY,2,NBPOLY,DP(1,1,L),G5,G1)
C        ON PLONGE G1 DANS AE
         CALL PLONAD(-1,NBPOLY,NBPOLY,1,1,IP,G1,G1,AE)
C
C        CALCUL DE G2
C        ------------
         CALL TAB0D(NBPOLY,1,2,P26(1,L),A13,G3)
         CALL TAB1D(NBPOLY,2,2,DP(1,1,L),A23,G3)
C
         CALL AB0D(NBPOLY,2,NBPOLY,G3,DP(1,1,L),G1)
C        ON PLONGE G2 DANS AE
         CALL PLONAD(-1,NBPOLY,NBPOLY,1,2,IP,G1,G1,AE)
C
C        CALCUL DE G3
C        ------------
         CALL TABAXD(NBPOLY,2,DP(1,1,L),A33,G1,G4,1)
C        ON PLONGE G3 DANS AE
         CALL PLONAD(1,NBPOLY,NBPOLY,2,2,IP,G1,G1,AE)
    5 CONTINUE
      END
