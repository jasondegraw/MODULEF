      CHARACTER*1 FUNCTION MAJUSC(C)
C **********************************************************************
C  BUT : TRANSFORMER UN CARACTERE  MINUSCULE EN MAJUSCULE
C **********************************************************************
      CHARACTER*1 C
      IF ('A' .LE. C .AND. C .LE. 'Z') THEN
         MAJUSC = CHAR(ICHAR(C) - 32)
      ELSE
         MAJUSC = C
      ENDIF
      END
