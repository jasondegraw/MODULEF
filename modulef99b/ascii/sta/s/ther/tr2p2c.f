      SUBROUTINE TR2P2C(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,NOREF,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---   INTERPOLATION DE LAGRANGE P2 ISOPARAMETRIQUE
C   PARAMETRES D''ENTREE : VOIR TR2P1D
C   --------------------
C   PARAMETRE RESULTAT :
C   ------------------
C   AE     : MATRICE DE RAIDEUR STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C            BAS ET DE LA GAUCHE VERS LA DROITE 21 COEEFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  MARINA VIDRASCU  DANIELE LEROY    PL GEORGE
C  ...................................................................
      DIMENSION  AE( *),X(*),Y(*),DELTA(3),DEL11(3),DEL12(3),DEL22(3),
     +           DF11(3),DF12(3),DF21(3),DF22(3),DPX(3,6),DPY(3,6),
     +           SUR(*),ARET(*),NOREF(*),NOTELM(*)
       COMMON/THELA0/INDV,INDICS,INDL,INDP,X21,X31,X41,X42,X54,X61,X63,
     +               X65,Y21,Y31,Y41,Y42,Y54,Y61,Y63,Y65,DESUR(3),
     +               POIDA(3),NMMM(998)
      DATA DPX/ -1.00,1.00,-1.00,  2*1.00,-1.00, 4*0.00,-2.00,2.00,
     +         0.00,2*2.00,  0.00,2*-2.00 /
      DATA DPY/ -1.00,1.00,-1.00,  3*0.00,  -1.00,2*1.00, 2*-2.00,0.00,
     +         2*2.00,0.00,  2.00,-2.00,0.00 /
C
C     DPX : VALEUR DE LA DERIVEE PAR RAPPORT A X AUX NOEUDS MILIEU DE
C           COTE,SUR LE TRIANGLE DE REFERENCE
C     DPY : MEME CHOSE AVEC DERIVEE PAR RAPPORT A Y
C
C     FORMULE D'INTEGRATION  NUMERIQUE UTILISANT LES MILIEUX DES COTES
C     EXACTE POUR LES POLYNOMES DE DEGRE DEUX
C
      NMMAST = 21
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LSUR   = 3
         LARET  = 3
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         X21  = (X(2))-(X(1))
         X31  = (X(3))-(X(1))
         X41  = (X(4))-(X(1))
         X42  = (X(4))-(X(2))
         X54  = (X(5))-(X(4))
         X61  = (X(6))-(X(1))
         X63  = (X(6))-(X(3))
         X65  = (X(6))-(X(5))
C
         Y21  = (Y(2))-(Y(1))
         Y31  = (Y(3))-(Y(1))
         Y41  = (Y(4))-(Y(1))
         Y42  = (Y(4))-(Y(2))
         Y54  = (Y(5))-(Y(4))
         Y61  = (Y(6))-(Y(1))
         Y63  = (Y(6))-(Y(3))
         Y65  = (Y(6))-(Y(5))
C
         INDICS  = 1
      END IF
C
      DF11(1) = 2.00*Y54+Y61+Y63
      DF11(2) = 2.00*Y54-Y61-Y63
      DF11(3) = Y31
C
      DF12(1) = -Y21
      DF12(2) =  2.00*Y65+Y41+Y42
      DF12(3) = (2.00*Y65-Y41-Y42)
C
      DF21(1) = -(2.00*X54+X61+X63)
      DF21(2) = -(2.00*X54-X61-X63)
      DF21(3) = -X31
C
      DF22(1) = X21
      DF22(2) = -(2.00*X65+X41+X42)
      DF22(3) = -(2.00*X65-X41-X42)
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = - ( X(1) + X(2) + X(3) )  + 4. * ( X(4) + X(5) + X(6) )
         YG = - ( Y(1) + Y(2) + Y(3) )  + 4. * ( Y(4) + Y(5) + Y(6) )
         XG = XG / 9.
         YG = YG / 9.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SUR(1))
      END IF
      IF ( NOTELM(1) .GT. 0 ) THEN
C        --   MATERIAU ISOTROPE
         C1 = SUR(1)
         DO 5 I=1,3
            DELTA(I)=(DF11(I)*DF22(I)-DF12(I)*DF21(I))*6.00
            DELTA(I)=C1/DELTA(I)
            DEL11(I)=(DF11(I)*DF11(I)+DF21(I)*DF21(I))*DELTA(I)
            DEL22(I)=(DF12(I)*DF12(I)+DF22(I)*DF22(I))*DELTA(I)
            DEL12(I)=(DF11(I)*DF12(I)+DF21(I)*DF22(I))*DELTA(I)
    5    CONTINUE
      ELSE
C        --  MATERIAU ANISOTROPE
         C1 = SUR(1)
         C2 = SUR(2)
         C3 = SUR(3)
         DO 7 I=1,3
            DELTA(I)=(DF11(I)*DF22(I)-DF12(I)*DF21(I))*6.00
            DEL11(I)=(C1*DF11(I)*DF11(I)+C3*DF21(I)*DF21(I)
     +            +2.*C2*DF21(I)*DF11(I))/DELTA(I)
            DEL12(I)=(C1*DF12(I)*DF11(I)+C3*DF21(I)*DF22(I)
     +            +C2*(DF21(I)*DF12(I)+DF22(I)*DF11(I)))/DELTA(I)
            DEL22(I)=(C1*DF12(I)*DF12(I)+C3*DF22(I)*DF22(I)
     +            +2.*C2*DF22(I)*DF12(I))/DELTA(I)
    7    CONTINUE
      END IF
C     --   CONTRIBUTION SURFACIQUE
      L = 0
      DO 10 J=1,6
         DO 10 I=1,J
            L=L+1
            AE(L)=0.00
            DO 9 K=1,3
               AE(L)=AE(L)+DPX(K,I)*DPX(K,J)*DEL11(K)+(DPX(K,I)*DPY(K,J)
     +               +DPX(K,J)*DPY(K,I))*DEL12(K)+DPY(K,I)*DPY(K,J)*
     +                DEL22(K)
    9       CONTINUE
   10 CONTINUE
C     --   LES TERMES SUR LES ARETES
       POIDA(1) = 1./6.
       POIDA(2) = POIDA(1)
       POIDA(3) = 4. * POIDA(1)
C
       IF ( NOREF(1) .GT. 0 ) THEN
          IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
             DO 20 K=1,3
                KK = K
                IF ( K .EQ. 3 ) KK = 4
                XG = X(KK)
                YG = Y(KK)
                LONG   = 1
                N      = 0
                CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARET(K))
   20        CONTINUE
          END IF
          I1  = 1
          I2  = 2
          I12 = 4
          CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
          AE( 1) = AE( 1) + DESUR(1) * ARET(1)
          AE( 3) = AE( 3) + DESUR(2) * ARET(2)
          AE(10) = AE(10) + DESUR(3) * ARET(3)
       END IF
C
       IF ( NOREF(2) .GT. 0 ) THEN
          IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
             DO 30 K=1,3
                KK = K + 1
                IF ( K .EQ. 3 ) KK = 5
                XG = X(KK)
                YG = Y(KK)
                LONG   = 1
                N      = 0
                CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARET(K+3))
   30        CONTINUE
          END IF
          I1  = 2
          I2  = 3
          I12 = 5
          CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
          AE( 3) = AE( 3) + DESUR(1) * ARET(4)
          AE( 6) = AE( 6) + DESUR(2) * ARET(5)
          AE(15) = AE(15) + DESUR(3) * ARET(6)
       END IF
C
       IF ( NOREF(3) .GT. 0 ) THEN
          IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
             DO 40 K=1,3
                KK = K + 2
                IF ( K .EQ. 3 ) KK = 6
                XG = X(KK)
                YG = Y(KK)
                LONG   = 1
                N      = 0
                CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARET(K+6))
   40        CONTINUE
          END IF
          I1  = 3
          I2  = 1
          I12 = 6
          CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
          AE( 6) = AE( 6) + DESUR(1) * ARET(7)
          AE( 1) = AE( 1) + DESUR(2) * ARET(8)
          AE(21) = AE(21) + DESUR(3) * ARET(9)
       END IF
       END
