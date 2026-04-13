      FUNCTION  NBARET(NCGE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NOMBRE D'ARETES D'UN ELEMENT EN FONCTION DU CODE DE
C ---   L'ELEMENT :  1 : NOEUD ----------> 10 : CHARNIERE
C       POINT DE VUE ELEMENT FINI ( UN SEGMENT N'A PAS D'ARETE )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU     I.N.R.I.A.     JANVIER 83
C ....................................................................
      DIMENSION NARET(10)
      DATA NARET/ 0, 0, 3, 4, 6, 9, 12, -100, 2,6/
      NBARET = NARET(NCGE)
      END
