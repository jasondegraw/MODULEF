      CHARACTER*1 FUNCTION MAJUSC(C)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSFORMER UNE LETTRE MINUSCULE EN MAJUSCULE
C     VERSION IBM
C----------------------------------------------------------------------
C UPDATE BY : G. SERIANI  - OGS - TRIESTE (ITALY)   SEPTEMBER 1987
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*1 C
*
      MAJUSC = C
      IF(LLE('a',C).AND.LLE(C,'z')) THEN
          MAJUSC = CHAR(ICHAR(C)+64)
      ENDIF
      RETURN
      END
