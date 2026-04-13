      FUNCTION INDI (K,MAT5,J)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                FUNCTION  INDI
C               --------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT   EST-CE-QUE DANS LA LIGNE STOCKEE A PARTIR DE L'ADRESSEK
C         IL Y A  UN ELEMENT NON NUL DANS LA COLONNE J ?
C         OUI   RECHERCHE DE L'ADRESSE
C         NON   INDI=0
C
C   PARAMETRES D'ENTREE
C   -------------------
C   K     ADRESSE DANS AMAT5 DU PREMIER
C         COEFFICIENT DE LA LIGNE EN QUESTION
C   AMAT5 VOIR SP AMA1GC
C   J     NO COLONNE CHERCHEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEURS       LUCIA  DELLA CROCE - GIANNI SACCHI
C                        IST.AN.NUM.  C.N.R.  -PAVIA-
C                                OCTOBRE 1980
C
C ......................................................................
C
C ......................................................................
      DIMENSION MAT5(*)
   10 J1=MAT5(K)
      IF(J1-J) 20,30,40
C
   20 K=K+1
      GO TO 10
C
   30 INDI=K
      RETURN
C
   40 INDI=0
      END
