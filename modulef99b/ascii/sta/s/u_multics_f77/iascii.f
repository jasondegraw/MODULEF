      FUNCTION IASCII(CARAC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER LE CODE ASCII D'UN CARACTERE
C
C PARAMETRE D'ENTREE :
C     CARAC : CARACTERE A CODER
C
C VERSION : BULL/MULTICS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*1 CARAC
      IASCII = ICHAR(CARAC)
      END
