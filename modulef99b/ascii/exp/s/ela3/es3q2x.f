      SUBROUTINE ES3Q2X(NTYP,NPE,NPFACE,NOREF,NDSM,NPI,POIDS,NPIS,
     +                  POISMS,IJT,X,Y,Z,VOL,SUR,VP,VDPQ2,VDPQ1,VDPSQ2,
     +                  VDPSQ1,VPS,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :   CALCUL DU SECOND MEMBRE ELEMENTAIRE
C     ---     D UN ELEMENT  HEXA3Q2D OU HEXA3Q2C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PARAMETRES D ENTREE
C     -------------------
C     NTYP          : TYPE DE L ELEMENT ,0 = DROIT,1 = COURBE
C     NPE           : NOMBRE DE POINTS DE L ELEMENT
C     NPFACE        : NOMBRE DE POINTS D UNE FACE D UN ELEMENT
C     NOREF         : NUMERO DE REFERENCE DE L ELEMENT TRAITE
C     NDSM          : NOMBRE DE SECONDS MEMBRES
C     NPI           : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CUBE DE REFERENCE
C     POIDS         : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C     NPIS          : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CARRE DE REFERENCE
C     POISMS        : POIDS DE LA FORMULE D INTEGRATION SUR LE CARRE
C     IJT           : PERMUTATION
C     X,Y,Z         : COORDONNEES DES NOEUDS DE L ELEMENT
C     VOL,SUR       : DONNEES VOLUMIQUES ET SURFACIQUES
C     POLQ2         : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     VDPQ2         : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     VDPSQ2        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q'2(2
C                   AUX POINTS D INTEGRATION
C     VDPQ1         : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3
C                   AUX POINTS D INTEGRATION
C     VDPSQ1        : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R2
C                   AUX POINTS D INTEGRATION
C     VPS           : VALEURS DES POLYNOMES DE BASE DE Q'2(R2)
C                   AUX POINTS D INTEGRATION
C     PARAMETRES RESULTATS
C     --------------------
C     BE            : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR   : J.N.RICHET    LAN189   1979   PL.GEORGE
C  ...................................................................
      DOUBLE PRECISION POIDS(*),POISMS(*),BE(NDSM,*),
     +       VOL(NDSM,3,*),SUR(NDSM,3,*),VP(20,*),VDPQ2(3,20,*),
     +       VDPQ1(3,8,*),VDPSQ2(2,8,*),VDPSQ1(2,4,*),VPS(8,*),
     +       DF(3,3,27),DFINV,DELTA,T(50),DFINS,DELTS
      INTEGER IJT( *),NOREF(*),NLOC(8,6)
      DIMENSION X(*),Y(*),Z(*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA(27),DFINV(3,3,27),
     +              DELTS(9),DFINS(2,3,9),NN(354)
      DATA NLOC/ 1, 4, 3, 2, 12, 11, 10,  9,
     +           1, 5, 8, 4, 13, 20, 16, 12,
     +           1, 2, 6, 5,  9, 14, 17, 13,
     +           5, 6, 7, 8, 17, 18, 19, 20,
     +           2, 3, 7, 6, 10, 15, 18, 14,
     +           3, 4, 8, 7, 11, 16, 19, 15/
      IF(INDICV)1,1,8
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
      INDICV = 1
    8 CONTINUE
C
C   TERMES DE VOLUME
C
      CALL AZEROD(1,NDSM,60,BE)
      DO 13 J=1,20
          DO 9 L=1,NPI
    9        T(L) = VP(J,L) * POIDS(L) * DELTA(L)
          DO 12 N=1,NDSM
             DO 11 I=1,3
                I1 = IJT(20 * (I-1) + J)
                DO 10 L=1,NPI
   10              BE(N,I1) = BE(N,I1) + T(L) * VOL(N,I,L)
   11        CONTINUE
   12     CONTINUE
   13 CONTINUE
C
C    TERMES DE BORDS
C
      DO 26 NF=1,6
         IF(NOREF(NF)) 26,26,14
   14    CONTINUE
C
         CALL AZEROD(2,3,NPIS,DFINS)
         IF ( NTYP ) 15,15,17
   15    CONTINUE
         DO 16 I=1,2
            DO 16 L=1,NPIS
               DO 16 K=1,NPFACE
                  M = NLOC(K,NF)
                  S = VDPSQ1(I,K,L)
                  DFINS(I,1,L) = DFINS(I,1,L) + S * X(M)
                  DFINS(I,2,L) = DFINS(I,2,L) + S * Y(M)
                  DFINS(I,3,L) = DFINS(I,3,L) + S * Z(M)
   16    CONTINUE
         GO TO 19
   17    DO 18 I=1,2
            DO 18 L=1,NPIS
               DO 18 K=1,NPFACE
                  M = NLOC(K,NF)
                  S = VDPSQ2(I,K,L)
                  DFINS(I,1,L) = DFINS(I,1,L) + S * X(M)
                  DFINS(I,2,L) = DFINS(I,2,L) + S * Y(M)
                  DFINS(I,3,L) = DFINS(I,3,L) + S * Z(M)
   18    CONTINUE
   19    CONTINUE
         DO 20 L=1,NPIS
            DELTS(L) = DSQRT(
     +      (DFINS(1,1,L)*DFINS(2,2,L)-DFINS(1,2,L)*DFINS(2,1,L))**2
     +    + (DFINS(1,2,L)*DFINS(2,3,L)-DFINS(1,3,L)*DFINS(2,2,L))**2
     +    + (DFINS(1,3,L)*DFINS(2,1,L)-DFINS(1,1,L)*DFINS(2,3,L))**2 )
   20    CONTINUE
         DO 25 J=1,8
            DO 21 L=1,NPIS
               T(L) = VPS(J,L) * DELTS(L) * POISMS(L)
   21       CONTINUE
            DO 24 N=1,NDSM
               DO 23 I=1,3
                  I1 = IJT(20 * (I-1) + NLOC(J,NF))
                  DO 22 L=1,NPIS
                     LL =  L + ( NF - 1 ) * NPIS
                     BE(N,I1) = BE(N,I1) + T(L) * SUR(N,I,LL)
   22             CONTINUE
   23          CONTINUE
   24       CONTINUE
   25    CONTINUE
   26 CONTINUE
      END
