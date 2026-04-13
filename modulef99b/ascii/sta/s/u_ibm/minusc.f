      CHARACTER*1 FUNCTION MINUSC(C)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : Transformer une lettre majuscule en minuscule
C Version ASCII
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P.LAUG  - INRIA - Avril 85
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*1 C
*
      I=ICHAR(C)
      IF (65.LT.I .AND. I.LE.90) THEN
         MINUSC=CHAR(I+32)
      ELSE
         MINUSC=C
      ENDIF
*
      RETURN
      END
