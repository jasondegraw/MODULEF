      SUBROUTINE ARRET(ICODE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ARRETER L'EXECUTION D'UN PROGRAMME MODULEF
C
C PARAMETRE D'ENTREE :
C     ICODE = 0 PAS D'ERREUR
C          /= 0 NUMERO DE CODE DE L'ERREUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 5508
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C ARRET NORMAL
C ------------
      IF (ICODE.EQ.0) THEN
         WRITE (IINFO('I'),*) 'ARRET NORMAL'
         STOP
C
C ARRET ERRONE
C ------------
C CALL TILT PROVOQUE VOLONTAIREMENT UNE ERREUR A L'EXECUTION CAR
C - OU BIEN LE SOUS-PROGRAMME TILT N'A PAS ETE PROGRAMME
C - OU BIEN IL A ETE PROGRAMME POUR INTERROMPRE L'EXECUTION
C   (DANS CE DERNIER CAS, IL N'EST PAS PORTABLE)
      ELSE
         WRITE (IINFO('I'),*) 'ARRET ERRONE, CODE ',ICODE
         CALL TILT
      END IF
      END
