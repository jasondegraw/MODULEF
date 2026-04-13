      SUBROUTINE TR2P2D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,ARETE,LARETE,NOREF,AE)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---    INTERPOLATION DE LAGRANGE P2 SUR UN TRIANGLE DROIT
C   PARAMETRES D''ENTREE :  VOIR TR2P1D
C   ---------------------
C   PARAMETRE RESULTAT :
C   --------------------
C   AE   : MATRICE DE RAIDEUR STOCKE DE FACON SYMETRIQUE DE HAUT EN BAS
C          ET DE LA GAUCHE VERS LA DROITE 21 COEEFICIENTS
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS OCTOBRE 1978
C   ...................................................................
C
      REAL X(*),Y(*)
      DIMENSION SURFAC(*),AE( *),H1(6,6),H2(6,6),H4(6,6),ARETE(*),
     +          NOTELM(*),NOREF(*)
      COMMON/THELA0/I,INDICS,INDICL,K,L,X21,Y21,X31,Y31,DELTA,C1,C2,C3,
     +          G1,G2,G4,DELTA1,DELTA2,DELTA3,DELT11,G,N1,NMMMM(1002)
      DATA H1/0.5,0.1666666666666666667,0.,-0.6666666666666666667
     +,0.,0.,  0.1666666666666666667,0.5,0.,-0.6666666666666666667
     +,0.,0.,  0.,0.,0.,0.,0.,0.,
     +-0.666666666666666667,-0.6666666666666666667,0.,
     +1.3333333333333333333,0.,0.,
     +0.,0.,0.,0.,
     +1.3333333333333333333,-1.3333333333333333333,
     +0.,0.,0.,0.,
     +-1.3333333333333333333,1.3333333333333333333/
      DATA H2/1.,0.166666666666666666667,0.166666666666667,
     +-0.6666666666666667,0.,-0.666666666666667,0.1666666666666667,
     +0.,-0.166666666666666667,-0.6666666666666666667,0.66666666666667,
     +0.,0.166666666666667,-0.1666666666666667,0.,0.,0.6666666666666667,
     +-0.666666666666667,-0.66666666666667,-0.66666666666667,
     +0.,1.3333333333333333,-1.333333333333333,1.3333333333333333,
     +0.,0.666666666666667,0.666666666666667,-1.333333333333333,
     +1.3333333333333333,-1.33333333333333333,-0.6666666666666667,0.,
     +-0.66666666666666667,1.3333333333333333,-1.3333333333333333,
     +1.3333333333333333/
      DATA H4/0.5,0.,0.16666666666666666666667,0.,0.,-0.6666666666666667
     +,  0.,0.,0.,0.,0.,0.,  0.16666666666666666666667
     +,0.,0.5,0.,0.,-0.666666666666666666667,
     +0.,0.,0.,1.333333333333333333333,-1.33333333333333333333333
     +,0.,  0.,0.,0.,-1.33333333333333333333333,1.3333333333333333333333
     +,0.,  -0.66666666666666666666667,0.,-0.66666666666666666667
     +,0.,0.,1.333333333333333333333333/
C
         NMMAST = 21
         NSTOC  = 1
C
         IF ( NOCAL .LE. 1 ) THEN
            NTYTA  = 2
            NINDI  = 1
            LSURFA = 3
            LARETE = 1
            RETURN
         END IF
C
         IF ( INDICS .LE. 0 ) THEN
            X21 = X(2)-X(1)
            X31 = X(3)-X(1)
            Y21 = Y(2)-Y(1)
            Y31 = Y(3)-Y(1)
            DELTA = X21*Y31-X31*Y21
            INDICS = 1
         END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) ) / 3.
         YG     = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SURFAC(1))
      END IF
         IF ( NOTELM(1) .GT. 0 ) THEN
C           -- MATERIAU ISOTROPE
            C1=SURFAC(1)/DELTA
            G1= C1 * ( Y31 * Y31 + X31 * X31)
            G2=-C1 * ( Y21 * Y31 + X21 * X31)
            G4= C1 * ( Y21 * Y21 + X21 * X21)
         ELSE
C           -- MATERIAU ANISOTROPE
            C1=SURFAC(1)/DELTA
            C2=SURFAC(2)/DELTA
            C3=SURFAC(3)/DELTA
            G1=( C1 * Y31 -C2 * X31)*Y31 + (-C2 * Y31 + C3 * X31)*X31
            G2=(-C1 * Y21 +C2 * X21)*Y31 + ( C2 * Y21 - C3 * X21)*X31
            G4=( C1 * Y21 -C2 * X21)*Y21 + (-C2 * Y21 + C3 * X21)*X21
         END IF
C        -- CONTRIBUTION SURFACIQUE
         N1 = 0
            DO 21 K=1,6
                 DO 22 L=1,K
                 N1=N1+1
                 AE(N1)=G1 * H1(K,L) + G2 * H2(K,L) + G4 * H4(K,L)
   22            CONTINUE
   21       CONTINUE
C        -- LES TERMES DES ARETES
         IF ( NOREF(1) .GT. 0 ) THEN
            IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
               XG     = ( X(1) + X(2) ) / 2.
               YG     = ( Y(1) + Y(2) ) / 2.
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARETE(1))
            END IF
            DELTA1=SQRT(X21*X21 + Y21*Y21)
            DELT11=4.*DELTA1*ARETE(1)/30.
            AE( 1)=AE( 1)+DELT11
            AE( 3)=AE( 3)+DELT11
            AE(10)=AE(10)+DELT11*4.
            AE( 2)=AE( 2)-DELT11/4.
            DELT11=DELT11*0.5
            AE( 7)=AE( 7)+DELT11
            AE( 8)=AE( 8)+DELT11
         END IF
C
         IF ( NOREF(2) .GT. 0 ) THEN
            IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
               XG     = ( X(3) + X(2) ) / 2.
               YG     = ( Y(3) + Y(2) ) / 2.
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARETE(2))
            END IF
            DELTA2=SQRT((X(3)-X(2))**2 + (Y(3)-Y(2))**2)
            DELT11=4.*DELTA2*ARETE(2)/30.
            AE( 3)=AE( 3)+DELT11
            AE( 6)=AE( 6)+DELT11
            AE(15)=AE(15)+DELT11*4.
            AE( 5)=AE( 5)-DELT11/4.
            DELT11=DELT11*0.5
            AE(12)=AE(12)+DELT11
            AE(13)=AE(13)+DELT11
         END IF
C
         IF ( NOREF(3) .GT. 0 ) THEN
            IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
               XG     = ( X(3) + X(1) ) / 2.
               YG     = ( Y(3) + Y(1) ) / 2.
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARETE(3))
            END IF
            DELTA3=SQRT(X31*X31 + Y31*Y31)
            DELT11=4.*DELTA3*ARETE(3)/30.
            AE( 1)=AE( 1)+DELT11
            AE( 6)=AE( 6)+DELT11
            AE(21)=AE(21)+DELT11*4.
            AE( 4)=AE( 4)-DELT11/4.
            DELT11=DELT11*0.5
            AE(16)=AE(16)+DELT11
            AE(18)=AE(18)+DELT11
         END IF
         END
