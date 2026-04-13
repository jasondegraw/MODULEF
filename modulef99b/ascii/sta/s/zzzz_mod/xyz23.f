      SUBROUTINE XYZ23(I,NUPOIN,NUMREF,X,Y,X3,Y3,Z3)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   PERMETTRE DE GENERER LES SECTIONS LORS DE L'APPEL DE MA2D3D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  EN ENTREE :
C  -----------
C   I      : NUMERO DE LA SECTION
C   NUPOIN : NUMERO DU POINT DE LA SURFACE PLANE DE REFERENCE
C   NUMREF : NUMERO DE REFERENCE DU POINT
C   X,Y    : COORDONNEE DU POINT NUPOIN SUR LE PLAN
C  EN SORTIE :
C  -----------
C  X3,Y3,Z3 : COORDONNEES DU POINT SUR LA SECTION I
C  ...................................................................
  100 FORMAT(' ** ERREUR XYZ23: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
      END
