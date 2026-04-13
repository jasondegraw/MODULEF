      SUBROUTINE TM2P2D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SURFAC,LSURFA,AE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE MASSE
C   ---    INTERPOLATION DE LAGRANGE P2 SUR UN TRIANGLE DROIT
C   PARAMETRES D''ENTREE : VOIR TM2P1D
C   ---------------------
C   PARAMETRE RESULTAT :
C   --------------------
C    AE  : MATRICE DE MASSE STOCKE DE FACON SYMETRIQUE DE HAUT EN BAS
C          ET DE LA GAUCHE VERS LA DROITE 21 COEFFICIENTS
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR: A.PERRONNET LAN189 ET IRIA PARIS OCTOBRE 1978
C   ................................................................
      REAL X(*),Y(*)
      DIMENSION SURFAC(*),AE( *),NOTELM(*)
      COMMON/THELA0/I,INDICS,INDICL,K,L,X21,Y21,X31,Y31,DELTA,C1,C2,C3,
     +              G1,G2,G4,DELTA1,DELTA2,DELTA3,DELT11,G,
     +              C60,C445,C245,C360,C90,ROTDEL,NMMMM(997)
C
      NSTOC  = 1
      NMMAST = 21
C
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LSURFA = 1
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
         XG = ( X(1) + X(2) + X(3) ) / 3.
         YG = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SURFAC)
      END IF
      ROTDEL = SURFAC(1)*DELTA
      C60  = ROTDEL/60.
      C245 = 2.*ROTDEL/45.
      C445 = 2.*C245
      C360 = -ROTDEL/360.
      C90  = -ROTDEL/90.
C     -- INITIALISATIONS A ZERO
      DO 1 I=7,18
         AE(I) = 0.
    1 CONTINUE
C     -- 3-ERS COEFFICIENTS DIAGONAUX
      K = 0
      DO 2 I=1,3
         K = K + I
         AE(K) = C60
    2 CONTINUE
C     -- 3 DERNIERS COEFFICIENTS DIAGONAUX
      DO 3 I=4,6
         K = K + I
         AE(K) = C445
    3 CONTINUE
C     -- SOMMET A SOMMET
      AE( 2) = C360
      AE( 4) = C360
      AE( 5) = C360
C     -- SOMMET A MILIEU
      AE( 9) = C90
      AE(11) = C90
      AE(17) = C90
C     -- MILIEU A MILIEU
      AE(14) = C245
      AE(19) = C245
      AE(20) = C245
      END
