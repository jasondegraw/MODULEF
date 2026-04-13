      FUNCTION  NBFACG(NCGE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NOMBRE DE FACES D'UN ELEMENT EN FONCTION DU CODE DE
C ---   L'ELEMENT :  1 : NOEUD ----------> 10 : CHARNIERE
C       POINT DE VUE GEOMETRIQUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU     I.N.R.I.A.     JANVIER 83
C ....................................................................
      DIMENSION NFACE(10)
      DATA NFACE/ 0, 1, 1, 1, 4, 5, 6, -100, 1, 1/
      NBFACG = NFACE(NCGE)
      END
