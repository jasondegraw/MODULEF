      REAL FUNCTION RINFO (MOTCLE)
C ======================================================================
C
C BUT : RETOURNER UNE INFORMATION DE TYPE REAL
C ----- *** VERSION VAX ***
C
C PARAMETRES D'ENTREE : MOTCLE  : NATURE DE L'INFORMATION A RETOURNER,
C ---------------------           EN CLAIR
C
C AUTEUR :   SOCIETE SIMULOG
C --------   Les Quadrants
C            3, avenue du Centre
C            78182  Saint Quentin en Yvelines
C
C            tel : (1) 30.64.49.79
C
C ======================================= ( PRODUIT SIMULOG ) ==========
C
      CHARACTER*(*) MOTCLE
C
      DATA PETIT  /.29387359E-38/
      DATA GRAND  /1.7014117E+38/
      DATA PRECIS /1.1920929E-07/
C
C PLUS PETIT REEL POSITIF = 2**-128
C
      IF (MOTCLE .EQ. 'PETIT') THEN
C
         RINFO = PETIT
C
C PLUS GRAND REEL  2**127
C
      ELSE IF (MOTCLE .EQ. 'GRAND') THEN
C
         RINFO = GRAND
C
C PRECISION = PLUS PETIT NOMBRE P TEL QUE 1 + (P/2) > 1
C EN SIMPLE PRECISION  = 2**-23
C
      ELSE IF (MOTCLE .EQ. 'PRECISION') THEN
C
         RINFO = PRECIS
C
C ERREUR
C
      ELSE
C
         WRITE (IINFO('I'),*) 'RINFO : MOT-CLE INCONNU : ', MOTCLE
         RINFO = 0.
C
      END IF
C
      END
