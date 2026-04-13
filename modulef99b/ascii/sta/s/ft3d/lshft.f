      INTEGER FUNCTION LSHFT(INT,NBSHIF)
      INTEGER INT,NBSHIF
C  *****************************************************************
C   BUT EFFECTUER UN DECALAGE DE NBSHIF A GAUCHE SUR INT ( INT >= 0 )
C ******************************************************************

      IF (INT .LT. 0) THEN
        CALL BUG3D(21)
      ENDIF
      LSHFT=INT*(2**NBSHIF)
      END
