      FUNCTION  NBAREG(NCODE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NOMBRE D'ARETES D'UN ELEMENT EN FONCTION DU CODE DE
C ---   L'ELEMENT :  1 : NOEUD ----------> 10 : CHARNIERE
C       POINT DE VUE GEOMETRIQUE ( UN SEGMENT A UNE ARETE )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU     I.N.R.I.A.     JANVIER 83
C ....................................................................
      DIMENSION NARET(10)
      DATA NARET/ 0, 1, 3, 4, 6, 9, 12, -100, 2,6/
      NBAREG = NARET(NCODE)
      END
