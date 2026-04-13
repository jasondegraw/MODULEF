      SUBROUTINE EC3Q2X(NTYP,NPE,IJT,NPI,POIDS,X,Y,Z,ELAS,VDPQ2,VDPQ1,
     +                  POLQ2,POLQ1,SIGMAE,DSIGMA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES TABLEAUX SIGMAE ET DSIGMA
C  ---        CONTRAINTES ELEMENTAIRES D UN ELEMENT
C             HEXA3Q2D OU HEXA3Q2C ELASTIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C  -------------------
C  NTYP         : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C  NPE          : NOMBRE DE POINTS DE L ELEMENT
C  IJT          : PERMUTATION
C  NPI          : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                 SUR LE CUBE DE REFERENCE
C  POIDS        : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  X,Y,Z        : COORDONNEES DES NOEUDS DE L ELEMENT
C  ELAS         : MATRICE D ELASTICITE DE L ELEMENT
C  VDPQ2        : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C  VDPQ1        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C  POLQ2        : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C  POLQ1        : VALEURS DES POLYNOMES DE BASE DE Q1(R3)
C  POUR CES POL. OU DP. CES VALEURS  SONT AUX POINTS D INTEGRATION
C  PARAMETRES RESULTATS :
C  --------------------
C  SIGMAE       : COORDONNEES DES POINTS OU ON CALCULE LES CONTRAINTE
C  DSIGMA       : VALEURS DES CONTRAINTES ELEMENTAIRES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS  : J.N.RICHET    LAN189   1979   PL.GEORGE
C  ...................................................................
      INTEGER IJT( *),NU(9)
      REAL X(*),Y(*),Z(*),SIGMAE(3,*)
      DOUBLE PRECISION POIDS(*),ELAS(6,*),VDPQ1(3,8,*),
     +                 VDPQ2(3,20,*),POLQ1(8,*),POLQ2(20,*),
     +                 DEFO(6,9),G,GBLOC,B,C,DSIGMA(6,60,*),DFINV,
     +                 DF(3,3,27),DELTA
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA(27),DFINV(3,3,27),G(6,9),
     +              B(3,20),C(3,20),GBLOC(2,3,9),NN(24)
      DATA NU / 1, 3, 9, 7, 14, 19, 21, 27, 25/
      DATA NBPCC /9/
      DATA DEFO/1.D+00, 8*0D0, 1.D+00, 7*0D0, 1.D+00, 3*0D0, 1.D+00,
     +          3*0D0, 1.D+00, 8*0D0, 1.D+00, 6*0D0, 1.D+00, 4*0D0,
     +          1.D+00, 3*0D0, 1.D+00, 3*0D0 /
C
C   -----  CALCUL DE DELTA  -----
C
      IF ( INDICV ) 1,1,8
    1 CALL AZEROD(3,3,NPI,DF)
      IF ( NTYP ) 2,2,4
C    ELEMENT  3Q2 DROIT
    2 DO 3 L=1,NPI
         DO 3 I=1,3
            DO 3 N=1,NPE
               DF(I,1,L) = DF(I,1,L) + VDPQ1(I,N,L) * X(N)
               DF(I,2,L) = DF(I,2,L) + VDPQ1(I,N,L) * Y(N)
               DF(I,3,L) = DF(I,3,L) + VDPQ1(I,N,L) * Z(N)
    3 CONTINUE
      GO TO 6
C    ELEMENT 3Q2 COURBE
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
      INDICV = 1
    8 CONTINUE
      CALL AB0D(6,6,9,ELAS,DEFO,G)
      DO 9 I=1,3
         DO 9 J=1,3
            J2 = 3*(J-1) + I
            DO 9 K=1,2
               DO 9 M=1,3
                  I1 = 3 * ( K - 1 ) + I
                  J1 = 3 * ( M - 1 ) + J
                  GBLOC(K,M,J2) = G(I1,J1)
    9 CONTINUE
      DO 11 L=1,NBPCC
         CALL AB0D(3,3,20,DFINV(1,1,NU(L)),VDPQ2(1,1,NU(L)),B)
C        B = DELTA * (DF)-1 * VDPQ2(NU(L))
         DO 11 K=1,2
            DO 11 M=1,3
               DO 10 I=1,3
                  DO 10 J=1,20
                     C(I,J) = 0.D+00
                     DO 111 KK=1,3
                        IND = 3 * ( KK - 1 ) + I
                        C(I,J) = C(I,J) + GBLOC(K,M,IND) * B(KK,J)
  111                CONTINUE
                     I1 =  3 * ( K - 1 ) + I
                     J1 = 20 * ( M - 1 ) + J
                     DSIGMA(I1,IJT(J1),L) = C(I,J) / DELTA(NU(L))
   10         CONTINUE
   11 CONTINUE
      CALL AZEROR(1,3,NBPCC,SIGMAE)
      IF ( NTYP ) 12,12,15
   12 CONTINUE
      DO 14 NL=1,NBPCC
         DO 13 J=1,NPE
            SIGMAE(1,NL) = SIGMAE(1,NL) + POLQ1(J,NU(NL)) * X(J)
            SIGMAE(2,NL) = SIGMAE(2,NL) + POLQ1(J,NU(NL)) * Y(J)
            SIGMAE(3,NL) = SIGMAE(3,NL) + POLQ1(J,NU(NL)) * Z(J)
   13    CONTINUE
   14 CONTINUE
      RETURN
   15 DO 17 NL=1,NBPCC
         DO 16 J=1,NPE
            SIGMAE(1,NL) = SIGMAE(1,NL) + POLQ2(J,NU(NL)) * X(J)
            SIGMAE(2,NL) = SIGMAE(2,NL) + POLQ2(J,NU(NL)) * Y(J)
            SIGMAE(3,NL) = SIGMAE(3,NL) + POLQ2(J,NU(NL)) * Z(J)
   16 CONTINUE
   17 CONTINUE
      END
