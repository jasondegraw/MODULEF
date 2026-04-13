      FUNCTION  NBSOME(NCGE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER LE NOMBRE DE SOMMETS D'UN ELEMENT EN FONCTION DU CODE
C ---   DE L'ELEMENT :  1 : NOEUD ---------> 10 : CHARNIERE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MARINA VIDRASCU     I.N.R.I.A.     JANVIER 83
C ....................................................................
      DIMENSION NSOME(10)
      DATA NSOME/ 1, 2, 3, 4, 4, 6, 8, -100, 3,6/
  100 FORMAT( ' ** ERREUR NBSOME: CODE ELEMENT INCONNU , NCGE =',I6)
      IF (NCGE .GT. 10 .OR. NCGE .LE. 0) THEN
        IMPRIM = IINFO('I')
        WRITE(IMPRIM,100) NCGE
        CALL ARRET(10)
      ENDIF
      NBSOME = NSOME(NCGE)
      END
