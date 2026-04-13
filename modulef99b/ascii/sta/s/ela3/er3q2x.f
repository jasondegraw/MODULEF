      SUBROUTINE ER3Q2X(NTYP,NPE,X,Y,Z,ELAS,NPI,POIDS,IJT,VDPQ2,VDPQ1,
     +                  AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR
C  ---     D UN ELEMENT  HEXA3Q2D OU HEXA3Q2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  NTYP        : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C  NPE         : NOMBRE DE POINTS DE L ELEMENT
C  X,Y,Z       : COORDONNEES DES NOEUDS DE L ELEMENT
C  ELAS        : TENSEUR  D ELASTICITE DE L ELEMENT
C  NPI         : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                SUR LE CUBE DE REFERENCE
C  POIDS       : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  IJT         : PERMUTATION
C  VDPQ2       : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  VDPQ1       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C                AUX POINTS D INTEGRATION
C  PARAMETRES RESULTATS :
C  --------------------
C  AE          : MATRICE ELEMENTAIRE DE RAIDEUR STOCKEE SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS  : J.N.RICHET    LAN189   1979   PL.GEORGE
C  ..................................................................
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION POIDS(*),ELAS(6,*),AE(*),AUX(20,3),AUX1(9,6),
     +                 VDPQ1(3,8,*),VDPQ2(3,20,*),G,DELTA,DFINV,
     +                 G11(3,3),G12(3,3),G13(3,3),G23(3,3),G22(3,3),
     +                 G33(3,3),DF(3,3,27),A1(400),B,T,DEFO(6,9),A2
      INTEGER IJT( *)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA(27),DFINV(3,3,27),B(3,3),
     +              A2(3,20),G(9,9),NN(180)
      DATA DEFO/ 1.D+00, 8*0D0, 1.D+00, 7*0D0, 1.D+00, 3*0D0,
     +           1.D+00, 3*0D0, 1.D+00, 8*0D0, 1.D+00, 6*0D0,
     +           1.D+00, 4*0D0, 1.D+00, 3*0D0, 1.D+00, 3*0D0 /
      IF ( INDICV ) 1,1,8
    1 CONTINUE
      CALL AZEROD(3,3,NPI,DF)
      IF ( NTYP ) 2,2,4
    2 CONTINUE
      DO 3 L=1,NPI
         DO 3 I=1,3
            DO 3 N=1,NPE
               DF(I,1,L) = DF(I,1,L) + VDPQ1(I,N,L) * X(N)
               DF(I,2,L) = DF(I,2,L) + VDPQ1(I,N,L) * Y(N)
               DF(I,3,L) = DF(I,3,L) + VDPQ1(I,N,L) * Z(N)
    3 CONTINUE
      GO TO 6
    4 DO 5  L=1,NPI
         DO 5 I=1,3
            DO 5 N=1,NPE
               DF(I,1,L) = DF(I,1,L) + VDPQ2(I,N,L) * X(N)
               DF(I,2,L) = DF(I,2,L) + VDPQ2(I,N,L) * Y(N)
               DF(I,3,L) = DF(I,3,L) + VDPQ2(I,N,L) * Z(N)
    5 CONTINUE
    6 CONTINUE
      DO 7 L=1,NPI
         CALL AINV3D(DF(1,1,L),DFINV(1,1,L),DELTA(L))
    7 CONTINUE
      INDICV=1
    8 CONTINUE
      IOPT = 1
      CALL TABAWD(9,6,DEFO,ELAS,G,AUX1,IOPT)
      DO 9 I=1,3
         I1 = 3 + I
         I2 = 6 + I
         DO 9 J=1,3
            J1 = 3 + J
            J2 = 6 + J
            G11(I,J) = G(I,J)
            G12(I,J) = G(I,J1)
            G13(I,J) = G(I,J2)
            G22(I,J) = G(I1,J1)
            G23(I,J) = G(I1,J2)
            G33(I,J) = G(I2,J2)
    9 CONTINUE
      CALL AZEROD(1,1,1830,AE)
      DO 25 L=1,NPI
         T = POIDS(L) / DELTA(L)
         CALL AB0D(3,3,20,DFINV(1,1,L),VDPQ2(1,1,L),A2)
         I=1
         CALL TABAYD(20,3,A2,G11,A1,AUX,IOPT)
         GO TO 12
   10    CALL TABAYD(20,3,A2,G22,A1,AUX,IOPT)
         GO TO 12
   11    CALL TABAYD(20,3,A2,G33,A1,AUX,IOPT)
   12    CONTINUE
         I1=20*(I-1)
         DO 16 I2=1,20
            I3=IJT(I1+I2)
            DO 16 J2=I2,20
                J3=IJT(I1+J2)
                IF(J3-I3) 14,13,13
   13           K=J3*(J3-1)/2+I3
                GO TO 15
   14           K=I3*(I3-1)/2+J3
   15           CONTINUE
                IJ2 = J2 * ( J2 - 1 ) / 2 + I2
                AE(K) = AE(K) + A1(IJ2)*T
   16    CONTINUE
         I = I + 1
         IF(I-3) 10,11,17
   17    I = 1
         J = 2
         CALL TABAWD(20,3,A2,G12,A1,AUX,IOPT)
         GO TO 20
   18    I = 1
         J = 3
         CALL TABAWD(20,3,A2,G13,A1,AUX,IOPT)
         GO TO 20
   19    I = 2
         J = 3
         CALL TABAWD(20,3,A2,G23,A1,AUX,IOPT)
   20    I1 = 20*(I-1)
         J1 = 20*(J-1)
         DO 24 I2=1,20
            I3 = IJT(I1 + I2)
            DO 24 J2=1,20
            J3 = IJT(J1 + J2)
            IF(J3-I3) 22,21,21
   21       K = J3*(J3-1)/2 + I3
            GO TO 23
   22       K = I3*(I3-1)/2 + J3
   23       CONTINUE
            IJ2 = 20 * ( J2 - 1 ) + I2
            AE(K) = AE(K) + A1(IJ2)*T
   24    CONTINUE
         IF(I + J-4) 18,19,25
   25    CONTINUE
      END
