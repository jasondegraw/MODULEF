      INTEGER FUNCTION CLE(X,Y,X0,Y0,DMX,NX,DMY,NY)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RETOURNE LA CLE ASSOCIEE AU POINT (X,Y) DANS LE MAILLAGE VIRTUEL
C ---
C
C IN :
C --
C X,Y   : COORDONNEES DU POINT.
C X0,Y0 : COORDONNEES DU COIN INFERIEUR GAUCHE DU MAILLAGE VIRTUEL.
C DM    : PAS DU MAILLAGE VIRTUEL.
C NX    : NOMBRE DE CASES EN ABSCISSE DU MAILLAGE VIRTUEL.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER NX,NY
      REAL X,Y,X0,Y0,DMX,DMY
      INTEGER INDI,INDJ

C---- INDICES VIRTUELS EN ABSCISSE INDI ET EN ORDONNEE INDJ ------------

      INDI = INT((X-X0)/DMX)
      INDJ = INT((Y-Y0)/DMY)

C---- CLE ASSOCIEE AU POINT (X,Y) --------------------------------------

      CLE = INDI + INDJ*NX

      END

