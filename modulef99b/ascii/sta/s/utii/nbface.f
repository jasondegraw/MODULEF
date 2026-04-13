      FUNCTION  NBFACE(NCGE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NOMBRE DE FACES D'UN ELEMENT EN FONCTION DU CODE DE
C ---   L'ELEMENT :  1 : NOEUD ----------> 10 : CHARNIERE
C       POINT DE VUE ELEMENT FINI 
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU     I.N.R.I.A.     JANVIER 83
C ....................................................................
      DIMENSION NFACE(10)
      DATA NFACE/ 0, 0, 0, 0, 4, 5, 6, -100, 0, 0/
      NBFACE = NFACE(NCGE)
      END
