      CHARACTER*1 FUNCTION MAJUSC(C)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORMER UNE LETTRE MINUSCULE EN MAJUSCULE
C VERSION ASCII
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*1 C
      INTEGER I

      I = ICHAR(C)
      IF (97.LE.I .AND. I.LE.122) THEN
         MAJUSC = CHAR(I-32)
      ELSE
         MAJUSC = C
      ENDIF
      END
