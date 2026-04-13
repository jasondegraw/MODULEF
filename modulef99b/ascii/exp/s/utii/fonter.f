      SUBROUTINE FONTER(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. FONTER          (FONCTIONS INTERPRETEES)
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     LIBERER DE LA PLACE MEMOIRE LORSQUE L'UTILISATION
C     DES FONCTIONS INTERPRETEES EST TERMINEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 508
C ......................................................................
      DIMENSION M(*)
      CALL TUER(':III',M)
      CALL TUER(':RRR',M)
      CALL TUER(':LLL',M)
      CALL TUER(':CCC',M)
      CALL TUER(':DDD',M)
      CALL TUER(':OPN',M)
      CALL TUER(':OPT',M)
      CALL TUER(':SYM',M)
      CALL TUER(':EXP',M)
      END
