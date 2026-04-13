      SUBROUTINE TR2Q2X(NBPOL,NPI,POIDS,POL,DP,NOTELM,NDSDE,
     +                  X,Y,SUR,ARET,NOREF,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C    ---   ELEMENT :  Q2 PRIME LAGRANGE ISOPARAMETRIQUE
C    PARAMETRE D ENTREE :
C    -------------------
C    NBPOL  : NOMBRE DE POLYNOME DE BASE ( 8 )
C    NPI    : NOMBRE DE POINTS D INTEGRATION ( 9 )
C    POIDS  : LES POIDS DE LA FORMULE D INTEGRATION
C    POL    : VALEURS DES POLYNOMES AUX POINTS D I.N.
C    DP     : IDEM POUR LES DERIVES DES POLYNOMES
C    PARAMETRE RESULTAT :
C    ------------------
C    AE     : MATRICE DE RAIDEUR STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C             BAS ET DE GAUCHE A DROITE .
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :    PL GEORGE  . INRIA .  10.82
C  ....................................................................
      DIMENSION X(*),Y(*),AE(*),SUR(*),ARET(*),NOREF(*),DP(2,8,*),
     +          POIDS(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,DELTA(9),F11(9),F12(9),
     +              F21(9),F22(9),DESUR(3),POIDA(3),DFINV(4,9),TH(2,2),
     +              DFIDP(2,8,9),AUX1(36),NXX(749)
C
C    -----   CALCUL DE DELTA AUX NPI NOEUDS  -----
C
      IF ( INDICS .LE. 0 ) THEN
         DO 2 K=1,NPI
            F11(K) = 0.D0
            F12(K) = 0.D0
            F21(K) = 0.D0
            F22(K) = 0.D0
    2    CONTINUE
         DO 4 K=1,NPI
            DO 3 I=1,NBPOL
               F11(K) = F11(K) + DP(1,I,K) * X(I)
               F12(K) = F12(K) + DP(2,I,K) * X(I)
               F21(K) = F21(K) + DP(1,I,K) * Y(I)
               F22(K) = F22(K) + DP(2,I,K) * Y(I)
    3      CONTINUE
           DELTA(K) = F11(K) * F22(K) - F12(K) * F21(K)
    4    CONTINUE
         INDICS = 1
      END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = - ( X(1)+X(2)+X(3)+X(4) )  + 2. * ( X(5)+X(6)+X(7)+X(8) )
         YG = - ( Y(1)+Y(2)+Y(3)+Y(4) )  + 2. * ( Y(5)+Y(6)+Y(7)+Y(8) )
         XG = XG / 4.
         YG = YG / 4.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SUR(1))
      END IF
      IF( NOTELM(1) .LT. 0 ) THEN
C        --      CAS ANISOTROPE
         TH(1,1) = SUR(1)
         TH(1,2) = SUR(2)
         TH(2,1) = TH(1,2)
         TH(2,2) = SUR(3)
      ELSE
C        --      CAS ISOTROPE
         TH(1,1) = SUR(1)
         TH(1,2) = 0.
         TH(2,1) = 0.
         TH(2,2) = TH(1,1)
      END IF
C
C  ----       CALCUL DE DFINV :  INVERSE DE DF    ----
C
      DO 1 K=1,NPI
         DFINV(1,K) =   F22(K)
         DFINV(2,K) = - F12(K)
         DFINV(3,K) = - F21(K)
         DFINV(4,K) =   F11(K)
    1 CONTINUE
C
C  ----    CALCUL DE DFINV*DP  -----
C
      CALL AZEROR(2,NBPOL,NPI,DFIDP)
      DO 5 K=1,NPI
         CALL AB0R(2,2,NBPOL,DFINV(1,K),DP(1,1,K),DFIDP(1,1,K))
    5 CONTINUE
C
C  -----      COEFFICIENT DE LA MATRICE ELEMENTAIRE     -----
C
      DO 6 KIN=1,NPI
         CALL TABA2R(NBPOL,2,DFIDP(1,1,KIN),TH,AUX1)
         DO 7 J=1,NBPOL
            IFIN = J
            DO 8 I=1,IFIN
               KK = J * ( J -1 ) / 2  + I
               AE(KK) = AE(KK) + AUX1(KK) * POIDS(KIN) / DELTA(KIN)
    8       CONTINUE
    7    CONTINUE
    6 CONTINUE
C
C  -----  CONTRIBUTION DES FACES  -----
C
      POIDA(1) = 1./6.
      POIDA(2) = POIDA(1)
      POIDA(3) = 4. * POIDA(1)
C
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
            DO 20 K=1,3
               KK = K
               IF ( K .EQ. 3 ) KK = 5
               XG = X(KK)
               YG = Y(KK)
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARET(K))
   20       CONTINUE
         END IF
         I1  = 1
         I2  = 2
         I12 = 5
         CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
         AE(1 ) = AE(1 ) + ARET(1) * DESUR(1)
         AE(3 ) = AE(3 ) + ARET(2) * DESUR(2)
         AE(15) = AE(15) + ARET(3) * DESUR(3)
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            DO 30 K=1,3
               KK = K + 1
               IF ( K .EQ. 3 ) KK = 6
               XG = X(KK)
               YG = Y(KK)
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARET(K+3))
   30       CONTINUE
         END IF
         I1  = 2
         I2  = 3
         I12 = 6
         CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
         AE(3 ) = AE(3 ) + ARET(4) * DESUR(1)
         AE(6 ) = AE(6 ) + ARET(5) * DESUR(2)
         AE(21) = AE(21) + ARET(6) * DESUR(3)
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            DO 40 K=1,3
               KK = K + 2
               IF ( K .EQ. 3 ) KK = 7
               XG = X(KK)
               YG = Y(KK)
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARET(K+6))
   40       CONTINUE
         END IF
         I1  = 3
         I2  = 4
         I12 = 7
         CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
         AE(6 ) = AE(6 ) + ARET(7) * DESUR(1)
         AE(10) = AE(10) + ARET(8) * DESUR(2)
         AE(28) = AE(28) + ARET(9) * DESUR(3)
      END IF
C
      IF ( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTELM(5)) .GE. 20 ) THEN
            DO 50 K=1,3
               KK = K + 3
               IF ( K .EQ. 3 ) KK = 8
               XG = X(KK)
               YG = Y(KK)
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(4),XG,YG,N,LONG,ARET(K+9))
   50       CONTINUE
         END IF
         I1  = 4
         I2  = 1
         I12 = 8
         CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
         AE(10) = AE(10) + ARET(10) * DESUR(1)
         AE(1 ) = AE(1 ) + ARET(11) * DESUR(2)
         AE(36) = AE(36) + ARET(12) * DESUR(3)
      END IF
      END
