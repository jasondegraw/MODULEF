      SUBROUTINE EMPILE(P,PILE,HPILE,MAXPIL)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : EMPILE UN ENTIER.
C ---
C
C IN :
C --
C P      : ENTIER A EMPILER.
C MAXPIL : HAUTEUR MAXIMALE DE LA PILE.
C
C IN / OUT :
C --------
C PILE   : PILE D'ENTIERS.
C HPILE  : HAUTEUR COURANTE DE LA PILE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER P,PILE(MAXPIL),HPILE,MAXPIL

      IF (HPILE .GT. MAXPIL) THEN
        WRITE(*,*) 'ERREUR (EMPILE) : LA PILE EST PLEINE !'
      ELSE
        HPILE = HPILE + 1
        PILE(HPILE) = P
      ENDIF
      END

