         SUBROUTINE TM2P1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                     NDSDE,X,Y,SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE THERMIQUE
C   ---   PLEINE OU DIAGONALE
C         INTERPOLATION LAGRANGE DEGRE 1 SUR LE TRIANGLE DROIT
C   PARAMETRES D''ENTREE :
C   --------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE,INITIALISATIONS A FAIRE, 2 SINON
C   NOTELM : 1 ISOTROPE MATRICE DE MASSE PLEINE     ( + 20 )
C            2 ISOTROPE MATRICE DE MASSE DIAGONALE  ( + 20 )
C            < 0  ANISOTROPE                        ( - 20 )
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE MASSE
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE SES INDICES
C   NSTOC  : > 0 MATRICE SYMETRIQUE
C            = 0         DIAGONALE
C            < 0         NON SYMETRIQUE
C   NDSDE  : NUMERO DE SOUS-DOMAINE DE L''ELEMENT
C   X,Y    : COORDONNEES DES POINTS DE  L''ELEMENT
C   SUR    : TABLEAU CONTENANT LES DONNEES SURFACIQUES
C   LSUR   : LONGUEUR DE SUR ( EN MOTS ) , SUR(1) = CAPACITE CALORIFIQUE
C   PARAMETRE RESULTAT :
C   -------------------
C   AE    : SI NOTELM = 1
C          MATRICE DE MASSE STOCKEE DE FACON SYMETRIQUE DE HAUT EN BAS
C          ET DE GAUCHE A DROITE : 6 COEFFICIENTS
C           SI NOTELM = 2
C          MATRICE DE MASSE DIAGONALE  3 COEFFICIENTS DIAGONAUX
C           SI NOTELM < 0  CAS ANISOTROPE ( SANS INCIDENCE ICI )
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DANIELE LEROY  PL GEORGE  A PERRONNET . INRIA .
C  ....................................................................
      DIMENSION AE(*),X(*),Y(*),SUR(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              NWW(1013)
C
      NMMAST = 3
      NSTOC  = 0
      IF ( NOTELM(1) .EQ. 2 .OR. NOTELM(1) .EQ. 22 ) GO TO 1
      NMMAST = 6
      NSTOC  = 1
    1 IF ( NOCAL .LE. 1 ) THEN
         NTYTA  = 2
         NINDI  = 1
         LSUR   = 1
         RETURN
      END IF
      IF ( INDICS .LE. 0 ) THEN
         X21 = X(2)-X(1)
         Y21 = Y(2)-Y(1)
         X31 = X(3)-X(1)
         Y31 = Y(3)-Y(1)
         X32 = X(3)-X(2)
         Y32 = Y(3)-Y(2)
         DELTA = X21*Y31-X31*Y21
         INDICS = 1
      END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG = ( X(1) + X(2) + X(3) ) / 3.
         YG = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG = 1
         N    = 0
         CALL SPUTTH('CAPA',NDSDE,XG,YG,N,LONG,SUR)
      END IF
      IF(NOTELM(1) .EQ. 2 .OR. NOTELM(1) .EQ. 22 ) GO TO 2
C     --   MATRICE DE MASSE PLEINE NOTELM = 1
      BETA   = SUR(1) * DELTA / 24.
      AE(1) = BETA*2.
      AE(2) = BETA
      AE(3) = BETA*2
      AE(4) = BETA
      AE(5) = BETA
      AE(6) = BETA*2.
      RETURN
C     --   MATRICE DE MASSE DIAGONALE NOTELM = 2
    2 BETA   = SUR(1) * DELTA / 6.
      DO 3 N=1,3
         AE(N) = BETA
    3 CONTINUE
      END
