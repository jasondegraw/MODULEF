      SUBROUTINE TR2I1D(NDIM,NOCAL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  X,Y,SUR,LSUR,ARET,LARET,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN ELEMENT D'INTERFACE
C          ( CONTACT THERMIQUE NON PARFAIT ENTRE DEUX DOMAINES )
C   PARAMETRES D ENTREE :
C   -------------------
C   NDIM   : DIMENSION DE L'ESPACE
C   NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 POUR LE DEUXIEME APPEL
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE RAIDEUR
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE CES INDICES
C   NSTOC  : >0 MATRICE SYMETRIQUE
C            <0         NON SYMETRIQUE
C   X,Y    : COORDONNEES DES POINTS DE L'ELEMENT
C   SUR,ARET : TABLEAUX CONTENANT LES DONNEES
C   LSUR,LARET : LONGUEUR DE SUR ET ARET RESPECTIVEMENT
C   CAS NDIM = 2   TABLEAU SUR : COEFFICIENT D'ECHANGE A L'INTERFACE
C   PARAMETRE RESULTAT :
C   ------------------
C   AE     : MATRICE DE RAIDEUR STOCKEE DE MANIERE SYMETRIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : JEAN-JACQUES DROUX   UNIVERSITE DE NEUCHATEL  MARS 87
C   CORRECTIONS : JEAN-LUC DESBIOLLES  EPF-LAUSANNE             NOV  87
C  .....................................................................
      DIMENSION AE(10),X(4),Y(4),SUR(*),ARET(*)
      COMMON/THELA0/INDICS,AUX1,AUX2,ALONG,NWW(1020)
C
      NSTOC   =  1
      NMMAST  = 10
      IF ( NOCAL.LE.1 ) THEN
C
C ---- PREMIER APPEL
C
         NTYTA   = 2
         NINDI   = 1
         LSUR    = 3
         LARET   = 1
         RETURN
      ELSE
C
C ---- APPELS SUIVANTS
C
         IF ( INDICS.LE.0 ) THEN
            DX12   = X(1) - X(2)
            DY12   = Y(1) - Y(2)
            DX13   = X(1) - X(3)
            DY13   = Y(1) - Y(3)
            AUX1   = DX12*DX12 + DY12*DY12
            AUX2   = DX13*DX13 + DY13*DY13
            ALONG  = SQRT(AUX2)
            INDICS = 1
         ENDIF
         AUX3 = ALONG * SUR(1) / 3.
         AUX4 = ALONG * SUR(1) / 6.
         IF ( AUX1/AUX2 .LT. 0.1 )  THEN
C
C ---- L'ARETE 'DIMENSIONNELLE' SE TROUVE ENTRE LES POINTS 1 ET 4
C
            AE( 1) =  AUX3
            AE( 2) = -AUX3
            AE( 3) =  AUX3
            AE( 4) = -AUX4
            AE( 5) =  AUX4
            AE( 6) =  AUX3
            AE( 7) =  AUX4
            AE( 8) = -AUX4
            AE( 9) = -AUX3
            AE(10) =  AUX3
C
         ELSE
C
C ---- L'ARETE 'DIMENSIONNELLE' SE TROUVE ENTRE LES POINTS 1 ET 2
C
            AE( 1) =  AUX3
            AE( 2) =  AUX4
            AE( 3) =  AUX3
            AE( 4) = -AUX4
            AE( 5) = -AUX3
            AE( 6) =  AUX3
            AE( 7) = -AUX3
            AE( 8) = -AUX4
            AE( 9) =  AUX4
            AE(10) =  AUX3
C
         ENDIF
      ENDIF
C
      END
