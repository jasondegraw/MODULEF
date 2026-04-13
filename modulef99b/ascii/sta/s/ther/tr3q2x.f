      SUBROUTINE TR3Q2X(NTYP,NPE,X,Y,Z,COND,NPI,POIDS,NPIS,POISMS,
     +                  NPFACE,NOREF,NOTELM,GECH,VDPQ1,VDPQ2,VDPSQ1,
     +                  VDPSQ2,POLQ2S,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :   CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR
C     ---     D UN ELEMENT  HEXA3Q2D OU HEXA3Q2C
C     PARAMETRES D'ENTREE : VOIR TR2P1D
C     -------------------
C     NTYP        : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C     NPE         : NOMBRE DE POINTS DE L ELEMENT
C     NPI         : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CUBE DE REFERENCE
C     POIDS       : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C     NPIS        : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CARRE DE REFERENCE
C     POISMS      : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C     VDPQ2       : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     VDPQ1       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C                   AUX POINTS D INTEGRATION
C     PARAMETRES RESULTATS :
C     --------------------
C     AE          : MATRICE ELEMENTAIRE DE RAIDEUR
C                   STOCKEE SOUS FORME SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  : J.N.RICHET    LAN189   1979   PL.GEORGE
C  ..................................................................
      REAL X(*),Y(*),Z(*)
      DIMENSION POIDS(*),POISMS(*),COND(3,*),AE(*),GECH(9,*),
     +          VDPQ1(3,8,*),VDPQ2(3,20,*),VDPSQ1(2,4,*),NOTELM(*),
     +          VDPSQ2(2,8,*),POLQ2S(8,*),NLOC(8,6),NOREF(*),A1(210)
      COMMON/THELA0/INDICV,INDICS,IN3,IN4,DELTA(27),DFINV(3,3,27),
     +              DF(3,3,27),DFINS(6,9,6),DELTS(9,6),B(3,3),NN(120)
      DATA NLOC/ 1, 4, 3, 2, 12, 11, 10,  9,
     +           1, 5, 8, 4, 13, 20, 16, 12,
     +           1, 2, 6, 5,  9, 14, 17, 13,
     +           5, 6, 7, 8, 17, 18, 19, 20,
     +           2, 3, 7, 6, 10, 15, 18, 14,
     +           3, 4, 8, 7, 11, 16, 19, 15/
      IF ( INDICV .LE. 0 ) THEN
         CALL AZEROR(3,3,NPI,DF)
         IF ( NTYP ) 2,2,4
    2    CONTINUE
         DO 3 L=1,NPI
            DO 3 I=1,3
               DO 3 N=1,NPE
                  DF(I,1,L) = DF(I,1,L) + VDPQ1(I,N,L) * X(N)
                  DF(I,2,L) = DF(I,2,L) + VDPQ1(I,N,L) * Y(N)
                  DF(I,3,L) = DF(I,3,L) + VDPQ1(I,N,L) * Z(N)
    3    CONTINUE
         GO TO 6
    4    DO 5  L=1,NPI
            DO 5 I=1,3
               DO 5 N=1,NPE
                  DF(I,1,L) = DF(I,1,L) + VDPQ2(I,N,L) * X(N)
                  DF(I,2,L) = DF(I,2,L) + VDPQ2(I,N,L) * Y(N)
                  DF(I,3,L) = DF(I,3,L) + VDPQ2(I,N,L) * Z(N)
    5    CONTINUE
    6    CONTINUE
         DO 7 L=1,NPI
            CALL AINV3R(DF(1,1,L),DFINV(1,1,L),DELTA(L))
    7    CONTINUE
         INDICV=1
      END IF
C
C     -- TERMES DE VOLUMES
C
      CALL AZEROR(1,1,210,AE)
      DO 10 L=1,NPI
         T = POIDS(L) / DELTA(L)
         CALL TABA6R(3,3,DFINV(1,1,L),COND,B)
         CALL TABA2R(20,3,VDPQ2(1,1,L),B,A1)
         K = 0
         DO 9 J=1,20
            DO 9 I=1,J
               K = K + 1
               AE(K) = AE(K) + A1(K) * T
    9   CONTINUE
   10 CONTINUE
C
C     -- TERMES DE FACES
C
      DO 25 NF=1,6
         IF ( NOREF(NF) .GT. 0 ) THEN
               CALL AZEROR(6,9,1,DFINS(1,1,NF))
               IF ( NTYP .LE. 0 ) THEN
                   DO 14 I=1,2
                     DO 14 L=1,NPIS
                        DO 14 K=1,NPFACE
                           M = NLOC(K,NF)
                           T = VDPSQ1(I,K,L)
                           DFINS(I,L,NF)   = DFINS(I,L,NF)   + T * X(M)
                           DFINS(I+2,L,NF) = DFINS(I+2,L,NF) + T * Y(M)
                           DFINS(I+4,L,NF) = DFINS(I+4,L,NF) + T * Z(M)
   14             CONTINUE
               ELSE
                  DO 16 I=1,2
                     DO 16 L=1,NPIS
                        DO 16 K=1,NPFACE
                           M = NLOC(K,NF)
                           T = VDPSQ2(I,K,L)
                           DFINS(I,L,NF)   = DFINS(I,L,NF)   + T * X(M)
                           DFINS(I+2,L,NF) = DFINS(I+2,L,NF) + T * Y(M)
                           DFINS(I+4,L,NF) = DFINS(I+4,L,NF) + T * Z(M)
   16             CONTINUE
               END IF
               DO 18 L=1,NPIS
                  DELTS(L,NF) = SQRT(
     +     (DFINS(1,L,NF)*DFINS(4,L,NF)-DFINS(3,L,NF)*DFINS(2,L,NF))**2
     +   + (DFINS(3,L,NF)*DFINS(6,L,NF)-DFINS(5,L,NF)*DFINS(4,L,NF))**2
     +   + (DFINS(5,L,NF)*DFINS(2,L,NF)-DFINS(1,L,NF)*DFINS(6,L,NF))**2)
   18          CONTINUE
            DO 24 L=1,NPIS
               IF ( ABS(NOTELM(NF+1)) .GE. 20 ) THEN
                  XG = 0.
                  YG = 0.
                  ZG = 0.
                  IF ( NTYP .EQ. 1 ) THEN
                     DO 19  K=1,8
                        M = NLOC(K,NF)
                        XG = XG + POLQ2S(K,L) * X(M)
                        YG = YG + POLQ2S(K,L) * Y(M)
                        ZG = ZG + POLQ2S(K,L) * Z(M)
   19                CONTINUE
                  ELSE
                     DO 20  K=1,4
                        M = NLOC(K,NF)
                        XG = XG + POLQ2S(K,L) * X(M)
                        YG = YG + POLQ2S(K,L) * Y(M)
                        ZG = ZG + POLQ2S(K,L) * Z(M)
   20                CONTINUE
                     DO 21  K=1,4
                        M   = NLOC(K,NF)
                        MP1 = NLOC(K+1,NF)
                        IF ( K .EQ. 4 ) MP1 = NLOC(1,NF)
                        XM = ( X(M) + X(MP1) ) / 2.
                        YM = ( Y(M) + Y(MP1) ) / 2.
                        ZM = ( Z(M) + Z(MP1) ) / 2.
                        XG = XG + POLQ2S(K+4,L) * XM
                        YG = YG + POLQ2S(K+4,L) * YM
                        ZG = ZG + POLQ2S(K+4,L) * ZM
   21                CONTINUE
                  END IF
                  LONG   = 1
                  CALL SPUTTH('ECHA',NOREF(NF),XG,YG,ZG,LONG,GECH(L,NF))
               END IF
               T = POISMS(L) * DELTS(L,NF) * GECH(L,NF)
               DO 23 I=1,8
                  DO 23 J=I,8
                     IF ( NLOC(J,NF)-NLOC(I,NF) .LT. 0 ) THEN
                        K = NLOC(I,NF) * (NLOC(I,NF)-1) / 2 + NLOC(J,NF)
                     ELSE
                        K = NLOC(J,NF) * (NLOC(J,NF)-1) / 2 + NLOC(I,NF)
                     END IF
                     AE(K) = AE(K) + POLQ2S(I,L) * POLQ2S(J,L) * T
   23          CONTINUE
   24       CONTINUE
          END IF
   25  CONTINUE
      END
