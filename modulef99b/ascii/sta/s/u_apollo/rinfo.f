      REAL FUNCTION RINFO(MOTCLE)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE REAL
C     *** VERSION MULTICS ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 3508
C.......................................................................
      CHARACTER*(*) MOTCLE
      INTEGER IPETIT,IGRAND
      EQUIVALENCE (IPETIT,PETIT),(GRAND,IGRAND)
      DATA IPETIT /16#00800000/
C     on a mis 7F7FFFFFFF plutot que 7FFFFFFFF  car il y a bug
      DATA IGRAND /16#7F7FFFFF/
C
C PLUS PETIT REEL POSITIF
      IF (MOTCLE .EQ. 'PETIT') THEN
         RINFO = PETIT
C
C PLUS GRAND REEL
      ELSE IF (MOTCLE .EQ. 'GRAND') THEN
         RINFO = GRAND
C
C ERREUR
      ELSE
         WRITE (IINFO('I'),*) 'RINFO : MOT-CLE INCONNU : ', MOTCLE
         RINFO = 0.
      END IF
      END
