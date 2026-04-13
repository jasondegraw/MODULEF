      REAL FUNCTION RINFO(MOTCLE)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE REAL
C     *** VERSION SUN ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 3508
C.......................................................................
      CHARACTER*(*) MOTCLE
C      DATA PETIT  /1.E-30/
C      DATA GRAND  /1.E+30/
      DATA PRECIS /5.961E-8/
C
C PLUS PETIT REEL POSITIF
      IF (MOTCLE .EQ. 'PETIT') THEN
C         RINFO = PETIT
C        RINFO = FLMIN()
        RINFO = 1.E-45
C
C PLUS GRAND REEL
      ELSE IF (MOTCLE .EQ. 'GRAND') THEN
C         RINFO = GRAND
        RINFO = FLMAX()
C
C PRECISION = PLUS PETIT NOMBRE P TEL QUE 1+P > 1 EN SIMPLE PRECISION
C SUR MULTICS, LA MANTISSE CONTIENT 27 BITS EN S.P., ET P = 2**-27
      ELSE IF (MOTCLE .EQ. 'PRECISION') THEN
         RINFO = PRECIS
C
C ERREUR
      ELSE
         WRITE (IINFO('I'),*) 'RINFO : MOT-CLE INCONNU : ', MOTCLE
         RINFO = 0.
      END IF
      END
