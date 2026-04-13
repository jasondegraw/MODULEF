      SUBROUTINE TS2I1D(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,LSUR,LARET,NDSM,
     +                  BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL D' UN SECOND MEMBRE FACTICE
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
C   BE    : SECOND MEMBRE MIS A ZERO IL NE SERA PAS CONSIDERE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : JEAN-JACQUES DROUX   UNIVERSITE DE NEUCHATEL  MARS 87
C   CORRECTIONS : JEAN-LUC DESBIOLLES  EPF-LAUSANNE             NOV  87
C  ....................................................................
      DIMENSION BE(NDSM,*)
C
      NMMAST  = 4*NDSM
      NSTOC   = -1
      IF ( NOCAL.LE.1 ) THEN
C
C ---- PREMIER APPEL
C
         NTYTA   = 2
         NINDI   = 2
         LARET   = NDSM
         LSUR    = 4*NDSM
         RETURN
C
      ELSE
         DO 20  I=1,NDSM
            DO 10  J=1,4
               BE(I,J) = 0.
   10       CONTINUE
   20    CONTINUE
      ENDIF
C
      END
