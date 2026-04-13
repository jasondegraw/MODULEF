      SUBROUTINE TM3Q2X(INDIC,NTYP,NPE,X,Y,Z,VOL,NPI,POIDS,
     +                  VDPQ1,VDPQ2,POLQ2,POPOQ2,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                             SP TM3Q2X
C                             ---------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT :   CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE D UN ELEMENT
C     ---     HEXA3Q2D OU HEXA3Q2C
C     PARAMETRES D ENTREE :
C     -------------------
C     INDIC       : OPTION DE TRAITEMENT CALCULEE A PARTIR DE NOTEL
C     NTYP        : TYPE DE L ELEMENT ,0=DROIT,1=COURBE
C     NPE         : NOMBRE DE POINTS DE L ELEMENT
C     X,Y,Z       : COORDONNEES DES NOEUDS DE L ELEMENT
C     VOL         : MASSE VOLUMIQUE CONSTANTE SUR L ELEMENT
C     NPI         : NOMBRE DE POINTS DE LA FORMULE D INTEGRATION
C                   SUR LE CUBE DE REFERENCE
C     POIDS       : POIDS DE LA FORMULE D INTEGRATION SUR LE CUBE
C     VDPQ1       : VALEURS DES DERIVES DES POLYNOMES DE BASE DE Q1(R3)
C                   AUX POINTS D INTEGRATION
C     VDPQ2       : VALEURS DES DERIVES DES POL DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     POLQ2       : VALEURS DES POLYNOMES DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     POPOQ2      : VALEURS DES PRODUITS DES POL DE BASE DE Q'2(R3)
C                   AUX POINTS D INTEGRATION
C     PARAMETRES RESULTATS :
C     --------------------
C     AE          : MATRICE ELEMENTAIRE DE MASSE STOCKEE
C                   SOUS FORME SYMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  :J.N.RICHET    LAN189   1979  PL.GEORGE
C  ..................................................................
C ...................................................................
      REAL X(*),Y(*),Z(*)
      DIMENSION POIDS(*),VOL(*),AE(*),POPOQ2(210,*),VDPQ1(3,8,*),
     +          VDPQ2(3,20,*),POLQ2(20,*)
      COMMON/THELA0/INDICV,IN2,IN3,IN4,DELTA(27),DFINV(3,3,27),
     +              DF(3,3,27),NN(507)
C
      CALL AZEROR(1,1,210,AE)
      IF ( INDICV ) 1,1,8
    1 CONTINUE
      CALL AZEROR(3,3,NPI,DF)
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
         CALL AINV3R(DF(1,1,L),DFINV(1,1,L),DELTA(L))
    7 CONTINUE
      INDICV=1
    8 IF ( INDIC ) 9,12,12
C     INDIC=1 OU 0 SUIVANT QUE POPOQ2 EST STOCKE OU NON
    9 DO 11 I=1,20
         DO 11 J=I,20
            T = 0.
            DO 10 L=1,NPI
               T = T + POLQ2(J,L) * POLQ2(I,L) * POIDS(L) * DELTA(L)
   10       CONTINUE
            K = J*(J-1)/2 + I
            AE(K ) = VOL(1)*T
   11 CONTINUE
      GO TO 15
   12 DO 14 I = 1,20
         DO 14 J=I,20
            K = J*(J-1)/2 + I
            T = 0.
            DO 13 L=1,NPI
                T = T + POPOQ2(K,L) * DELTA(L)
   13       CONTINUE
            AE(K ) = VOL(1)*T
   14 CONTINUE
   15 CONTINUE
      END
