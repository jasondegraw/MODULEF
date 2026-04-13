      SUBROUTINE TS3Q2X(NTYP,NPE,NPFACE,NOTEL,NOREF,NDSM,NPI,POIDS,NPIS,
     +           POISMS,NDSDE,X,Y,Z,VOL,SURF,POLQ2,VDPQ2,VDPQ1,VDPSQ2,
     +                  VDPSQ1,POLQ2S,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CALCUL DU SECOND MEMBRE ELEMENTAIRE
C  ---     D UN ELEMENT  HEXA3Q2D OU HEXA3Q2C
C  PARAMETRES D'ENTREE  : VOIR TS2P1D
C  -------------------
C  NTYP          : TYPE DE L ELEMENT ,0 = DROIT,1 = COURBE
C  NPE           : NOMBRE DE POINTS DE L ELEMENT
C  NPFACE        : NOMBRE DE POINTS D UNE FACE D UN ELEMENT
C  NPI           : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CUBE DE REFERENCE
C  POIDS         : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C  NPIS          : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CARRE DE REFERENCE
C  POISMS        : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C  POLQ2         : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C  VDPQ2         : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C  VDPSQ2        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q'2(R
C                   AUX POINTS D INTEGRATION
C  VDPQ1         : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3
C                   AUX POINTS D INTEGRATION
C  VDPSQ1        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R2
C                   AUX POINTS D INTEGRATION
C  POLQ2S        : VALEURS DES POLYNOMES DE BASE DE Q'2(R2)
C                   AUX POINTS D INTEGRATION
C  PARAMETRES RESULTATS :
C  --------------------
C  BE            : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR   : J.N.RICHET    LAN189   1979   PL.GEORGE
C  ...................................................................
      INTEGER NLOC(8,6),NMIL(2,12)
      DIMENSION POIDS(*),POISMS(*),BE(NDSM,*),NOREF(*),
     +       VOL(NDSM,*),SURF(NDSM,*),POLQ2(20,*),VDPQ2(3,20,*),
     +       VDPQ1(3,8,*),VDPSQ2(2,8,*),VDPSQ1(2,4,*),POLQ2S(8,*)
      DIMENSION X(*),Y(*),Z(*),NOTEL(*)
      COMMON/THELA0/INDICV,INDICS,IN3,IN4,DELTA(27),DFINV(3,3,27),
     +              DF(3,3,27),DFINS(6,9,6),DELTS(9,6),S(27),NN(102)
      DATA NLOC/ 1, 4, 3, 2, 12, 11, 10,  9,
     +           1, 5, 8, 4, 13, 20, 16, 12,
     +           1, 2, 6, 5,  9, 14, 17, 13,
     +           5, 6, 7, 8, 17, 18, 19, 20,
     +           2, 3, 7, 6, 10, 15, 18, 14,
     +           3, 4, 8, 7, 11, 16, 19, 15/
      DATA NMIL/ 1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,
     +           3, 7,  4, 8,  5, 6,  6, 7,  7, 8,  8, 5/
C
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
         INDICV = 1
      END IF
C
C     --  TERMES DE VOLUME
C
      CALL AZEROR(1,NDSM,60,BE)
      DO 13 J=1,20
          DO 9 L=1,NPI
             S(L) = POLQ2(J,L) * POIDS(L) * DELTA(L)
    9     CONTINUE
          DO 10 L=1,NPI
C
               IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
                  XG = 0.
                  YG = 0.
                  ZG = 0.
                  IF ( NTYP .EQ. 1 ) THEN
                     DO 30  K=1,20
                        XG = XG + POLQ2(K,L) * X(K)
                        YG = YG + POLQ2(K,L) * Y(K)
                        ZG = ZG + POLQ2(K,L) * Z(K)
   30                CONTINUE
                  ELSE
                     DO 31  K=1,8
                        XG = XG + POLQ2(K,L) * X(K)
                        YG = YG + POLQ2(K,L) * Y(K)
                        ZG = ZG + POLQ2(K,L) * Z(K)
   31                CONTINUE
                     DO 32  K=1,12
                        M   = NMIL(1,K)
                        MP1 = NMIL(2,K)
                        XM = ( X(M) + X(MP1) ) / 2.
                        YM = ( Y(M) + Y(MP1) ) / 2.
                        ZM = ( Z(M) + Z(MP1) ) / 2.
                        XG = XG + POLQ2(K+8,L) * XM
                        YG = YG + POLQ2(K+8,L) * YM
                        ZG = ZG + POLQ2(K+8,L) * ZM
   32                CONTINUE
                  END IF
                  LONG   = NDSM
                  CALL SPUTTH('SOUR',NDSDE,XG,YG,ZG,LONG,VOL(1,L))
               END IF
C
             DO 12 N=1,NDSM
                BE(N,J) = BE(N,J) + S(L) * VOL(N,L)
   12        CONTINUE
   10     CONTINUE
   13 CONTINUE
C
C     --  TERMES DE BORDS
C
      DO 27 NF=1,6
         IF ( NOREF(NF).GT. 0 ) THEN
            IF ( INDICS ) 15,15,22
C
   15       CALL AZEROR(6,9,1,DFINS(1,1,NF))
            IF ( NTYP ) 16,16,18
   16       CONTINUE
            DO 17 I=1,2
               DO 17 L=1,NPIS
                  DO 17 K=1,NPFACE
                     M = NLOC(K,NF)
                     T = VDPSQ1(I,K,L)
                     DFINS(I,L,NF)   = DFINS(I,L,NF)   + T * X(M)
                     DFINS(I+2,L,NF) = DFINS(I+2,L,NF) + T * Y(M)
                     DFINS(I+4,L,NF) = DFINS(I+4,L,NF) + T * Z(M)
   17       CONTINUE
            GO TO 20
   18       DO 19 I=1,2
               DO 19 L=1,NPIS
                  DO 19 K=1,NPFACE
                     M = NLOC(K,NF)
                     T = VDPSQ2(I,K,L)
                     DFINS(I,L,NF)   = DFINS(I,L,NF)   + T * X(M)
                     DFINS(I+2,L,NF) = DFINS(I+2,L,NF) + T * Y(M)
                     DFINS(I+4,L,NF) = DFINS(I+4,L,NF) + T * Z(M)
   19       CONTINUE
   20       CONTINUE
            INDICS = 1
            DO 21 L=1,NPIS
            DELTS(L,NF) = SQRT(
     +     (DFINS(1,L,NF)*DFINS(4,L,NF)-DFINS(3,L,NF)*DFINS(2,L,NF))**2
     +   + (DFINS(3,L,NF)*DFINS(6,L,NF)-DFINS(5,L,NF)*DFINS(4,L,NF))**2
     +   + (DFINS(5,L,NF)*DFINS(2,L,NF)-DFINS(1,L,NF)*DFINS(6,L,NF))**2)
   21       CONTINUE
   22       CONTINUE
            DO 26 J=1,8
               DO 23 L=1,NPIS
                  S(L) = POLQ2S(J,L) * DELTS(L,NF) * POISMS(L)
   23          CONTINUE
               DO 24 L=1,NPIS
                  LL =  L + ( NF - 1 ) * NPIS
                  I1 = NLOC(J,NF)
C
                  IF ( ABS(NOTEL(NF+1)) .GE. 20 ) THEN
                     XG = 0.
                     YG = 0.
                     ZG = 0.
                     IF ( NTYP .EQ. 1 ) THEN
                        DO 40  K=1,8
                           M = NLOC(K,NF)
                           XG = XG + POLQ2S(K,L) * X(M)
                           YG = YG + POLQ2S(K,L) * Y(M)
                           ZG = ZG + POLQ2S(K,L) * Z(M)
   40                   CONTINUE
                     ELSE
                        DO 41  K=1,4
                           M = NLOC(K,NF)
                           XG = XG + POLQ2S(K,L) * X(M)
                           YG = YG + POLQ2S(K,L) * Y(M)
                           ZG = ZG + POLQ2S(K,L) * Z(M)
   41                   CONTINUE
                        DO 42  K=1,4
                           M   = NLOC(K,NF)
                           MP1 = NLOC(K+1,NF)
                           IF ( K .EQ. 4 ) MP1 = NLOC(1,NF)
                           XM = ( X(M) + X(MP1) ) / 2.
                           YM = ( Y(M) + Y(MP1) ) / 2.
                           ZM = ( Z(M) + Z(MP1) ) / 2.
                           XG = XG + POLQ2S(K+4,L) * XM
                           YG = YG + POLQ2S(K+4,L) * YM
                           ZG = ZG + POLQ2S(K+4,L) * ZM
   42                   CONTINUE
                     END IF
                     LONG   = NDSM
                  CALL SPUTTH('FLUX',NOREF(NF),XG,YG,ZG,LONG,SURF(1,LL))
                  END IF
C
                  DO 25 N=1,NDSM
                     BE(N,I1) = BE(N,I1) + S(L) * SURF(N,LL)
   25             CONTINUE
   24          CONTINUE
   26       CONTINUE
         END IF
   27 CONTINUE
      END
