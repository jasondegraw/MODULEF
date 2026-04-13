      SUBROUTINE TM2I1D(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,LSUR,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE DE MASSE FACTICE
C   ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN ELEMENT D'INTERFACE
C          ( CONTACT THERMIQUE NON PARFAIT ENTRE DEUX DOMAINES )
C   PARAMETRES D ENTREE :
C   -------------------
C   NDIM   : DIMENSION DE L'ESPACE
C   NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 POUR LE DEUXIEME APPEL
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE RAIDEUR
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE CES INDICES
C   NDSM   : NOMBRE DE SECOND MEMBRES
C   PARAMETRE RESULTAT :
C   ------------------
C   AE     : MATRICE DE MASSE MISE A ZERO ELLE NE SERA PAS CONSIDEREE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : JEAN-JACQUES DROUX   UNIVERSITE DE NEUCHATEL  MARS 87
C   CORRECTIONS : JEAN-LUC DESBIOLLES  EPF-LAUSANNE             NOV  87
C  .....................................................................
      DIMENSION AE(*)
C
      NSTOC   = 0
      NMMAST  = 4
      IF ( NOCAL.LE.1 ) THEN
C
C ---- PREMIER APPEL
C
         NTYTA = 2
         NINDI = 1
         LSUR  = 1
         RETURN
C
      ELSE
         AE(1) = 0.
         AE(2) = 0.
         AE(3) = 0.
         AE(4) = 0.
      ENDIF
C
      END
