      INTEGER FUNCTION RSHFT(INT,NBSHIF)
      INTEGER INT,NBSHIF
C  *****************************************************************
C   BUT EFFECTUER UN DECALAGE DE NBSHIF A DROITE
C       NE FONCTIONNE QUE POUR LES NOMBRES POSITIFS
C      EST APPELEE PAR PERIF1 ET ITRCT1
C ******************************************************************
      IF (INT .LT. 0) THEN
        CALL BUG3D(22)
      ENDIF
      RSHFT=INT/2**NBSHIF
      END
