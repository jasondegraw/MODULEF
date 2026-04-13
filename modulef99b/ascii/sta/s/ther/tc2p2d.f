      SUBROUTINE TC2P2D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,NOREF,AE,IAE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DU VECTEUR FLUX THERMIQUE
C    ---   INTERPOLATION DE LAGRANGE P2 SUR UN TRIANGLE DROIT
C    PARAMETRES D'ENTREE :  VOIR TC2P1D
C    -------------------
C    PARAMETRE RESULTAT :
C    ------------------
C    AE     : TABLEAU DES VECTEURS FLUX DE CHAQUE ARETE
C    IAE    : TABLEAU EN EQUIVALENCE AVEC LE PRECEDENT LORS DE L APPEL
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS  AVRIL 1979
C   ....................................................................
      DIMENSION SURFAC(*),AE(*),IAE(*),X(*),Y(*)
      INTEGER NOREF(*),NOTELM(*)
      COMMON/THELA0/I,INDICS,INDICL,K,L,X21,Y21,X31,Y31,DELTA,C1,C2,C3,
     + G1,G2,G4,DELTA1,DELTA2,DELTA3,DELT11,G,N1,AUX1,AUX2,A1,A2,IDECAL,
     + IDC3,I1,N16,G3,NMMMMM(993)
C
      NSTOC = -1
C
      IF ( NOCAL .LE. 1 ) THEN
         NMMAST = 34
         NTYTA  = 2
         NINDI  = 1
         LSURFA = 3
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         X21    = X(2)-X(1)
         X31    = X(3)-X(1)
         Y21    = Y(2)-Y(1)
         Y31    = Y(3)-Y(1)
         DELTA  = X21*Y31-X31*Y21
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
C
      IF ( NOTELM(1) .GE. 0 ) THEN
C        --  MATERIAU ISOTROPE
         C1 =-SURFAC(1)/DELTA
         G1 =  C1 * Y31
         G2 = -C1 * X31
         G3 = -C1 * Y21
         G4 =  C1 * X21
      ELSE
C       --   MATERIAU ANISOTROPE
         C1 =-SURFAC(1)/DELTA
         C2 =-SURFAC(2)/DELTA
         C3 =-SURFAC(3)/DELTA
         G1 = C1 * Y31 -C2 * X31
         G2 = C2 * Y31 -C3 * X31
         G3 =-C1 * Y21 +C2 * X21
         G4 =-C2 * Y21 +C3 * X21
      END IF
C
      IDECAL = 10
      NBAR   = 3
C     -- LE FLUX SUR LES ARETES :
      DO 100 I=1,3
         N16 = 10 + 2*NBAR + 6*(I-1)
         I1 = I  + 1
         IF ( I .EQ. 3 ) THEN
             I1 = 1
         END IF
C        -- LA NORMALE NON NORMALISEE
         AUX1 =  Y(I1) - Y(I)
         AUX2 =- X(I1) + X(I)
C
         A1 = G1 * AUX1 + G2 * AUX2
         A2 = G3 * AUX1 + G4 * AUX2
C
         IAE(IDECAL+1) = I
         IAE(IDECAL+2) = NOREF(I)
         IDECAL = IDECAL + 2
C
         IF ( I .EQ. 1 ) THEN
C           --  1-ERE ARETE
            AE(N16+1) = -(A1+A2)
            AE(N16+2) =   A1
            AE(N16+3) = - A2
            A2        =   A2 * 2
            AE(N16+4) = - A2
            AE(N16+5) =   A2
            AE(N16+6) =   A2
         ELSE IF ( I .EQ. 2 ) THEN
C           --  2-EME ARETE
            AE(N16+1) = A1+A2
            AE(N16+2) = A1
            AE(N16+3) = A2
            A1        = 2 * (A1+A2)
            AE(N16+4) = -A1
            AE(N16+5) =  A1
            AE(N16+6) = -A1
         ELSE IF ( I .EQ. 3 ) THEN
C           --  3-EME ARETE
            AE(N16+1) = -(A1+A2)
            AE(N16+2) = - A1
            AE(N16+3) =   A2
            A1        =   2 * A1
            AE(N16+4) =   A1
            AE(N16+5) =   A1
            AE(N16+6) = - A1
         END IF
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
      IAE( 9) = 6
      IAE(10) = 0
      NMMAST  = 34
      END
