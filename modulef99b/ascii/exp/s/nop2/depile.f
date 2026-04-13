      SUBROUTINE DEPILE(P,PILE,HPILE,MAXPIL)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DEPILE UN ENTIER.
C ---
C
C IN :
C --
C MAXPIL : HAUTEUR MAXIMALE DE LA PILE.
C
C IN / OUT :
C --------
C PILE   : PILE D'ENTIERS.
C HPILE  : HAUTEUR COURANTE DE LA PILE.
C
C OUT :
C ---
C P      : ENTIER DEPILE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER P,PILE(MAXPIL),HPILE,MAXPIL

      IF (HPILE .EQ. 0) THEN
        WRITE(*,*) 'ERREUR (DEPILE) : LA PILE EST VIDE !'
      ELSE
        P = PILE(HPILE)
        HPILE = HPILE - 1
      ENDIF
      END

