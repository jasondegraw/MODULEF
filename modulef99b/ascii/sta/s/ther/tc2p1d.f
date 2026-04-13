      SUBROUTINE TC2P1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,NOREF,AE,IAE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DU VECTEUR FLUX THERMIQUE
C   ---  INTERPOLATION DE LAGRANGE P1 SUR UN TRIANGLE DROIT
C   PARAMETRES D'ENTREE :
C   -------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 POUR LE DEUXIEME APPEL
C   NOTELM : NOTELM(1) > 0  MATERIAU ISOTROPE
C                     < 0  MATERIAU ANISOTROPE
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE RAIDEUR
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE CES INDICES
C   NSTOC  : < 0 MATRICE NON SYMETRIQUE
C   X,Y    : COORDONNEES DES POINTS DE L'ELEMENT
C   SURFAC : TABLEAU CONTENANT LA MATRICE DE CONDUCTIVITE DE L ELEMENT
C   LSURFA : NOMBRE DE MOTS DU TABLEAU SURFAC
C   NOREF  : NUMEROS DE REFERENCE DES ARETES
C   PARAMETRE RESULTAT :
C   ------------------
C   AE     : TABLEAU DES VECTEURS FLUX DE CHAQUE ARETE
C   IAE    : TABLEAU EN EQUIVALENCE AVEC LE PRECEDENT LORS DE L'APPEL
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET ANALYSE NUMERIQUE ET INRIA PARIS  1988
C   ....................................................................
      DIMENSION SURFAC(*),AE(*),X(*),Y(*)
      INTEGER IAE(*),NOREF(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              DELT1,TH(3),C1,G1,G2,G3,G4,N16,DL1,
     +              A1,A2,AUX1,AUX2,NWW(998)
C
      NSTOC = -1
      IF ( NOCAL .LE. 1) THEN
         NMMAST = 25
         NTYTA  = 2
         NINDI  = 1
         LSURFA = 3
         RETURN
      ENDIF
C
      IF ( INDICS .LE. 0 ) THEN
         X21    = X(2)-X(1)
         X31    = X(3)-X(1)
         Y21    = Y(2)-Y(1)
         Y31    = Y(3)-Y(1)
         DELTA  = X21*Y31-X31*Y21
         INDICS = 1
      ENDIF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) ) / 3.
         YG     = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SURFAC(1))
      END IF
C
      IF ( NOTELM(1) .GE. 0 ) THEN
C        --  MATERIAU ISOTROPE
         C1 = - SURFAC(1)/DELTA
         G1 =  C1 * Y31
         G2 = -C1 * X31
         G3 = -C1 * Y21
         G4 =  C1 * X21
      ELSE
C        --  MATERIAU ANISOTROPE
         DL1= 1. / DELTA
         C1 = - SURFAC(1) * DL1
         C2 = - SURFAC(2) * DL1
         C3 = - SURFAC(3) * DL1
         G1 = C1 * Y31 - C2 * X31
         G2 = C2 * Y31 - C3 * X31
         G3 =-C1 * Y21 + C2 * X21
         G4 =-C2 * Y21 + C3 * X21
      ENDIF
C
      IDECAL = 10
      NBAR   = 3
C     -- LE FLUX SUR LES ARETES :
      DO 100 I=1,3
         N16    = 10 + 2*NBAR + 3*(I-1)
         I1 = I + 1
         IF( I .EQ. 3 ) THEN
            I1 =  1
         END IF
C        -- LA NORMALE NON NORMALISEE
         AUX1 =   Y(I1) - Y(I)
         AUX2 = - X(I1) + X(I)
C
         A1 = G1 * AUX1 + G2 * AUX2
         A2 = G3 * AUX1 + G4 * AUX2
C
         AE(N16+1) = -(A1+A2)
         AE(N16+2) =   A1
         AE(N16+3) =   A2
C
         IAE(IDECAL+1) = I
         IAE(IDECAL+2) = NOREF(I)
         IDECAL = IDECAL + 2
  100 CONTINUE
C     -- DESCRIPTEUR :
      IAE( 1) = 1
      IAE( 2) = 10
      IAE( 3) = IDECAL
      IAE( 4) = 1
      IAE( 5) = 2
      IAE( 6) = 3
      IAE( 7) = 2
      IAE( 8) = 1
      IAE( 9) = 3
      IAE(10) = 0
      NMMAST  = 25
      END
