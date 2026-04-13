      SUBROUTINE EM3Q2X(INDIC,NTYP,NPE,X,Y,Z,VOL,IJT,NPI,POIDS,
     +                  VDPQ1,VDPQ2,POLQ2,POPOQ2,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE D UN ELEMENT
C  ---     HEXA3Q2D OU HEXA3Q2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  INDIC       : OPTION DE TRAITEMENT CALCULEE A PARTIR DE NOTEL
C  NTYP        : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C  NPE         : NOMBRE DE POINTS DE L ELEMENT
C  X,Y,Z       : COORDONNEES DES NOEUDS DE L ELEMENT
C  VOL         : MASSE VOLUMIQUE CONSTANTE SUR L ELEMENT
C  IJT         : PERMUTATION
C  NPI         : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                SUR LE CUBE DE REFERENCE
C  POIDS       : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  VDPQ1       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C                AUX POINTS D INTEGRATION
C  VDPQ2       : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  POLQ2       : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  POPOQ2      : VALEURS DES PRODUITS DES POL DE BASE DE Q'2(R3)
C                AUX POINTS D INTEGRATION
C  PARAMETRES RESULTATS :
C  --------------------
C  AE          : MATRICE ELEMENTAIRE DE MASSE STOCKEE SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS  :J.N.RICHET    LAN189   1979  PL.GEORGE
C  ..................................................................
      REAL X(*),Y(*),Z(*)
      DOUBLE PRECISION POIDS(*),VOL(*),AE(*),DELTA,POPOQ2(210,*),
     +                 VDPQ1(3,8,*),VDPQ2(3,20,*),POLQ2(20,*),
     +                 DF(3,3,27),DFINV,T
      INTEGER IJT( *)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA(27),DFINV(3,3,27),NN(480)
C
      CALL AZEROD(1,1,1830,AE)
      IF ( INDICV ) 1,1,8
    1 CONTINUE
      CALL AZEROD(3,3,NPI,DF)
      IF ( NTYP ) 2,2,4
    2 DO 3 L=1,NPI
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
               DF(I,1,L) =DF(I,1,L) + VDPQ2(I,N,L) * X(N)
               DF(I,2,L) =DF(I,2,L) + VDPQ2(I,N,L) * Y(N)
               DF(I,3,L) =DF(I,3,L) + VDPQ2(I,N,L) * Z(N)
    5 CONTINUE
    6 CONTINUE
      DO 7 L=1,NPI
         CALL AINV3D(DF(1,1,L),DFINV(1,1,L),DELTA(L))
    7 CONTINUE
      INDICV=1
    8 IF ( INDIC ) 9,12,12
C     INDIC=1 OU 0 SUIVANT QUE POPOQ2 EST STOCKE OU NON
    9 DO 11 I=1,20
         I1 = IJT(I)
         I2 = IJT(20+I)
         I3 = IJT(40+I)
         DO 11 J=I,20
            T = 0.D+00
            DO 10 L=1,NPI
               T = T + POLQ2(J,L) * POLQ2(I,L) * POIDS(L) * DELTA(L)
   10       CONTINUE
            J1 = IJT(J)
            J2 = IJT(20+J)
            J3 = IJT(40+J)
            K1 = J1*(J1-1)/2 + I1
            K2 = J2*(J2-1)/2 + I2
            K3 = J3*(J3-1)/2 + I3
            AE(K1) = VOL(1)*T
            AE(K2) = AE(K1)
            AE(K3) = AE(K2)
   11 CONTINUE
      GO TO 15
   12 DO 14 I = 1,20
         I1 = IJT(I)
         I2 = IJT(20+I)
         I3 = IJT(40+I)
         DO 14 J=I,20
            K = J*(J-1)/2+I
            J1 = IJT(J)
            J2 = IJT(20+J)
            J3 = IJT(40+J)
            K1 = J1*(J1-1)/2+I1
            K2 = J2*(J2-1)/2+I2
            K3 = J3*(J3-1)/2+I3
            T = 0.D+00
            DO 13 L=1,NPI
                T = T + POPOQ2(K,L) * DELTA(L)
   13       CONTINUE
            AE(K1) = VOL(1)*T
            AE(K2) = AE(K1)
            AE(K3) = AE(K2)
   14 CONTINUE
   15 CONTINUE
      END
