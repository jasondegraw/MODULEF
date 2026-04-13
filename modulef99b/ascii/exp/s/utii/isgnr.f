      INTEGER FUNCTION ISGNR(X)
C ======================================================================
C BUT : SIGNE DE X
C ======================================================================
C
      IF ( X .GT. 0 ) THEN
         ISGNR = 1
      ELSE IF ( X .LT. 0 ) THEN
         ISGNR = -1
      ELSE
         ISGNR = 0
      ENDIF
      END
