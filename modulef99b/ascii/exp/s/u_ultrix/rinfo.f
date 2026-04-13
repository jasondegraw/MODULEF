      REAL FUNCTION RINFO(MOTCLE)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE REAL
C     *** VERSION SILISON GRAPHICS ( IRIS ) ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.-J. DROUX  ECOLE POLYTECHNIQUE FEDERALE LAUSANNE
C.......................................................................
      CHARACTER*(*) MOTCLE
C
C PLUS PETIT REEL POSITIF
      IF (MOTCLE .EQ. 'PETIT') THEN
         RINFO = 1.176 E-38
C
C PLUS GRAND REEL
      ELSE IF (MOTCLE .EQ. 'GRAND') THEN
         RINFO = 3.4028 E38
C
C ERREUR
      ELSE
         WRITE (IINFO('I'),*) 'RINFO : MOT-CLE INCONNU : ', MOTCLE
         RINFO = 0.
      END IF
      END   
