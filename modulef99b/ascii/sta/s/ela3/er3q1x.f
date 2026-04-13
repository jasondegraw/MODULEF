      SUBROUTINE ER3Q1X(NBPOLY,NPI,POIDS,POL,DPOL,VOLM,NDSDE,X,Y,Z,
     +                  NOTELM,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP ER3Q1X :    CALCUL DE LA RAIDEUR ELEMENTAIRE DE L' HEXA3Q1D
C  ---------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NBPOLY  : NOMBRE DE POLYNOMES
C  NPI     : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C  POIDS   : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  POL     : POLYNOMES DE BASE AUX POINTS D' INTEGRATION
C  DPOL    : IDEM POUR LES DERIVEES
C  VOLM    : TENSEUR  D' ELASTICITE DE L ELEMENT
C  NDSDE   : SOUS DOMAINE DE L' ELEMENT
C  X,Y,Z   : COORDONNEES DES NOEUDS DE L ELEMENT
C  NOTEL   : OPTION DE TRAITEMENT
C             -2  : ANISOTROPE
C            -102 : ANISOTROPE AVEC PERTES
C             -1  : ORTHOTROPE
C            -101 : ORTHOTROPE AVEC PERTES
C               1 : ISOTROPE
C             101 : ISOTROPE AVEC PERTES
C  OUT :
C  ---
C  AE      : MATRICE ELEMENTAIRE DE RAIDEUR STOCKEE SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :    PL.GEORGE INRIA 1983
C                       TECHSONIC   1994      TEL : 93 74 94 71 
C  ..................................................................
      DIMENSION X(*),Y(*),Z(*),NOTELM(*)
      DOUBLE PRECISION POL(8,*),DPOL(3,8,*),AE(*),F1,F2,F3,DFM1,DELTA,
     +                 DP,POIDS(*),ELAS(6,6,2),VOLM(*),DEFO(6,9),
     +                 G(9,9,2),G11(3,3,2),G12(3,3,2),G13(3,3,2),
     +                 G23(3,3,2),G22(3,3,2),KK(2),
     +                 G33(3,3,2),A1(64,2),B(3,3),T,AUX(8,3),AUX1(9,6)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,IJT(24),F1(9),F2(9),F3(9),
     +              DFM1(3,3,8),DP(3,8,8),DELTA(8),NXX(398)
      DATA DEFO/ 1.D+00, 8*0D0, 1.D+00, 7*0D0, 1.D+00, 3*0D0,
     +           1.D+00, 3*0D0, 1.D+00, 8*0D0, 1.D+00, 6*0D0,
     +           1.D+00, 4*0D0, 1.D+00, 3*0D0, 1.D+00, 3*0D0 /
      
      IF ( INDICV.LE.0 ) THEN
         CALL E13Q1D(NBPOLY,NPI,POL,DPOL,X,Y,Z)
         INDICV = 1
      END IF
C
C    F1 , F2 , F3 , DFM1 ,DELTA , IJT , DP PRETS A L EMPLOI
C    -------------------------------------------------------
      MOTEL = NOTELM(1)

C      IF ( IABS(MOTEL) .NE. 20 ) GO TO 3
      IF ( IABS(MOTEL) .LT. 20 ) GO TO 3
         IF ( MOTEL .GE. 0 .AND. MOTEL.LT.100) THEN
            MOTEL = MOTEL - 20
         ELSE IF ( MOTEL .GE. 0 .AND. MOTEL.GT.100) THEN
            MOTEL = MOTEL - 20 - 100
         ELSE IF ( MOTEL .LT. 0 .AND. IABS(MOTEL).LT.100) THEN
            MOTEL = MOTEL + 20 
         ELSE IF ( MOTEL .LT. 0 .AND. IABS(MOTEL).GT.100) THEN
            MOTEL = MOTEL + 20 + 100
         END IF

         XX = F1(9)
         YY = F2(9)
         ZZ = F3(9)
         NCOMP = 1
         LVAL  = 2
         IF ( MOTEL .LT. 0 .AND. IABS(MOTEL).LT.100) THEN
            LVAL = 21
            CALL SPELAS(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM)
         ELSE IF ( MOTEL .LT. 0 .AND. IABS(MOTEL).GT.100) THEN
            LVAL = 21*2
            CALL SPELAS(NDSDE,XX,YY,ZZ,NCOMP,LVAL,VOLM)
         END IF
 

    3 CONTINUE

      IF ( IABS(MOTEL).LT.100) THEN
         NOTE = MOTEL 
      ELSE IF (MOTEL.LT.0) THEN
         NOTE = MOTEL  + 100
      ELSE IF (MOTEL.GT.0) THEN
         NOTE = MOTEL  - 100
      END IF

      CALL E73ELA(VOLM,NOTE,ELAS(1,1,1))
      NIN3 = 1

      IF (MOTEL.EQ.101) THEN
         CALL E73ELA(VOLM(3),NOTE,ELAS(1,1,2))
         NIN3 = 2
      ELSE IF (MOTEL.EQ.-101) THEN
         CALL E73ELA(VOLM(10),NOTE,ELAS(1,1,2))
         NIN3 = 2
      ELSE IF (MOTEL.EQ.-102) THEN
         CALL E73ELA(VOLM(22),NOTE,ELAS(1,1,2))
         NIN3 = 2
      END IF

C
      IOPT = 1
      DO 8 IND3 = 1,NIN3
         CALL TABAWD(9,6,DEFO,ELAS(1,1,IND3),G(1,1,IND3),AUX1,IOPT)
         DO 9 I=1,3
            I1 = 3 + I
            I2 = 6 + I
            DO 9 J=1,3
               J1 = 3 + J
               J2 = 6 + J
               G11(I,J,IND3) = G(I,J,IND3)
               G12(I,J,IND3) = G(I,J1,IND3)
               G13(I,J,IND3) = G(I,J2,IND3)
               G22(I,J,IND3) = G(I1,J1,IND3)
               G23(I,J,IND3) = G(I1,J2,IND3)
               G33(I,J,IND3) = G(I2,J2,IND3)
    9    CONTINUE
    8 CONTINUE
   
      IF (IABS(MOTEL).LT.100) THEN 
         NNN = 300
      ELSE
         NNN = 300 * 2
      END IF 
      NNN2 = NNN / 2
      CALL AZEROD(1,1,NNN,AE)

      DO 25 L=1,NPI

         T = POIDS(L) / DELTA(L)
         I=1

         DO 100 IND3 = 1,NIN3
            CALL TABAYD(8,3,DP(1,1,L),G11(1,1,IND3),
     +                  A1(1,IND3),AUX,IOPT)
 100     CONTINUE
         GO TO 12

   10    CONTINUE
         DO 200 IND3 = 1,NIN3
            CALL TABAYD(8,3,DP(1,1,L),G22(1,1,IND3),
     +                  A1(1,IND3),AUX,IOPT)
 200     CONTINUE
         GO TO 12

   11    CONTINUE
         DO 300 IND3 = 1,NIN3
            CALL TABAYD(8,3,DP(1,1,L),G33(1,1,IND3),
     +                  A1(1,IND3),AUX,IOPT)
 300     CONTINUE
   12    CONTINUE

         I1 = 8 * (I-1)
         DO 16 I2=1,8
            I3 = IJT(I1+I2)
            DO 16 J2=I2,8
                J3 = IJT(I1+J2)
                IF(J3-I3) 14,13,13
   13           CONTINUE
                K = J3*(J3-1)/2+I3
                DO 400 IND3 = 1,NIN3
                  KK(IND3) = K + NNN2*(IND3-1)
  400           CONTINUE 
                GO TO 15

   14           CONTINUE
                K = I3*(I3-1)/2+J3
                DO 500 IND3 = 1,NIN3
                  KK(IND3) = K + NNN2*(IND3-1)
  500           CONTINUE

   15           CONTINUE
                IJ2 = J2 * ( J2 - 1 ) / 2 + I2
                DO 600 IND3 = 1,NIN3
                   KKK = KK(IND3)
                   AE(KKK) = AE(KKK) + A1(IJ2,IND3)*T
  600           CONTINUE

   16    CONTINUE
         I = I + 1
         IF(I-3) 10,11,17
   17    I = 1
         J = 2
         DO 700 IND3 = 1,NIN3
            CALL TABAWD(8,3,DP(1,1,L),G12(1,1,IND3),
     +                  A1(1,IND3),AUX,IOPT)
  700    CONTINUE
         GO TO 20
   18    I = 1
         J = 3
         DO 800 IND3 = 1, NIN3
            CALL TABAWD(8,3,DP(1,1,L),G13(1,1,IND3),
     +                  A1(1,IND3),AUX,IOPT)
  800    CONTINUE
         GO TO 20
   19    I = 2
         J = 3
         DO 900 IND3 = 1, NIN3
            CALL TABAWD(8,3,DP(1,1,L),G23(1,1,IND3),
     +                  A1(1,IND3),AUX,IOPT)
  900    CONTINUE
   20    I1 = 8 * (I-1)
         J1 = 8 * (J-1)
         DO 24 I2=1,8
            I3 = IJT(I1 + I2)
            DO 24 J2=1,8
            J3 = IJT(J1 + J2)
            IF(J3-I3) 22,21,21
   21       CONTINUE
            K = J3*(J3-1)/2 + I3
            DO 950 IND3 = 1,NIN3
               KK(IND3) = K + NNN2*(IND3-1)
  950       CONTINUE
            GO TO 23
   22       CONTINUE
            K = I3*(I3-1)/2 + J3
            DO 1000 IND3 = 1,NIN3
               KK(IND3) = K + NNN2*(IND3-1)
 1000       CONTINUE
   23       CONTINUE
            IJ2 = 8 * ( J2 - 1 ) + I2
            DO 1100 IND3 = 1,NIN3
               KKK = KK(IND3)
               AE(KKK) = AE(KKK) + A1(IJ2,IND3) * T
 1100       CONTINUE
   24    CONTINUE
         IF(I + J - 4) 18,19,25
   25 CONTINUE
      END
