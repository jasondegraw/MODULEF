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
      CHARACTER*1024 BUF
      INTEGER*4 SYSTEM,I
C     
      BUF = COM     
      IF (LEN(COM).GE.LEN(BUF)) THEN
        WRITE (*,*) 'EXEC : ARGUMENT TOO LONG '
      ELSE
        BUF(LEN(COM)+1:LEN(COM)+1) = CHAR(0)
        I = SYSTEM(BUF)
C     IF (I.NE.0) WRITE (*,*) 'EXEC : EXIT STATUS =', I
      ENDIF
      END
