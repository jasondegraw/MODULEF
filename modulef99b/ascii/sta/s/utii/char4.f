      CHARACTER*4 FUNCTION CHAR4(ICHAR4)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     REALISER LA CONVERSION : INTEGER A4 -> CHARACTER*4
C
C PARAMETRE D'ENTREE :
C     ICHAR4  : ENTIER CONTENANT 4 CARACTERES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 3508
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER ICHAR4
      CHARACTER*4 BUFFER
      WRITE (BUFFER,'(A4)') ICHAR4
      CHAR4 = BUFFER
      END
