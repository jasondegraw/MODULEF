      SUBROUTINE EXEC(COM)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EXECUTER UNE COMMANDE DU SYSTEME HOTE
C
C PARAMETRE D'ENTREE
C     COM : CHAINE CONTENANT LA COMMANDE
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) COM
C      WRITE (IINFO('I'),*) 'EXEC NON IMPLEMENTE : ',COM
C
      IF (IEXECC(COM) .EQ. -1)
     1    WRITE(IINFO('I'),*) 'EXEC FAILED', COM
C
      END
