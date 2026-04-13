       CHARACTER*1 FUNCTION MINUSC(C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORMER UNE LETTRE MAJUSCULE EN MINUSCULE
C VERSION ASCII
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*1 C
      INTEGER I

      I = ICHAR(C)
      IF (65.LE.I .AND. I.LE.90) THEN
         MINUSC = CHAR(I+32)
      ELSE
         MINUSC = C
      ENDIF
      END
