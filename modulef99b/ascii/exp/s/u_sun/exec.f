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
      INTEGER SYSTEM
C
      I = SYSTEM(COM)
C     IF (I.NE.0) WRITE (*,*) 'EXEC : EXIT STATUS =', I
      END
