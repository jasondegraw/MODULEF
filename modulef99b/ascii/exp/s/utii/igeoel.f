      INTEGER FUNCTION IGEOEL(NUELEM,GEO3)
C ======================================================================
C BUT RETORNER LE POINBTEUR D'UN ELEMENT DANS GEO3
C ======================================================================
C ENTREE:
C     NUELEM : NUMERO DE LE'EMENT
C     GEO3   : TABLEAU GEO3
C SORTIE:
C     IGEOEL : POINTEUR DE LE'EMENT DANS GEO3
C ======================================================================
C     A.GOLGOLAB INRIA JAN 1988
C ======================================================================
C
      INTEGER NUELEM,GEO3(*)
C
      IELEM = 1
      IGEOEL = 1
    1 CONTINUE
      IF ( IELEM .LT. NUELEM ) THEN
         IGEOEL = IGEOEL + GEO3(IGEOEL) + 2
         IELEM = IELEM + 1
         GOTO 1
      ENDIF
      END
