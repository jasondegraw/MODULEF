      SUBROUTINE INSCLE(C,PERE,MAXT,CLES,FILSG,FILSD,VCLES,RACINE,P)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INSERE UNE CLE DANS UN ARBRE BINAIRE DE RECHERCHE.
C ---
C
C IN :
C --
C C      : CLE A INSERER.
C PERE   : POINTEUR SUR LE PERE DE LA CLE C.
C MAXT   : TAILLE MAXIMALE DE L'ARBRE.
C CLES   : TABLEAU DES CLES DE L'ARBRE.
C
C IN / OUT :
C --------
C FILSG  : TABLEAU DU CHAINAGE DES FILS GAUCHES / DES PLACES VIDES.
C FILSD  : TABLEAU DU CHAINAGE DES FILS DROITS.
C VCLES  : TETE DE CHAINAGE DES PLACES VIDES DANS LE TABLEAU CLES.
C RACINE : POINTEUR SUR LA RACINE DE L'ARBRE.
C
C OUT :
C ---
C P      : POINTEUR SUR LA CLE C.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER C,PERE,P
      INTEGER MAXT,CLES(MAXT),FILSG(MAXT),FILSD(MAXT),VCLES,RACINE

      IF (VCLES .EQ. 0) THEN
        WRITE(*,*) 'ERREUR (INSCLE) : L''ARBRE EST PLEIN !'
      ELSE
        P = VCLES
        VCLES = FILSG(VCLES)
        CLES(P) = C
        IF (PERE .EQ. 0) THEN
          RACINE = P
        ELSE IF (C .LT. CLES(PERE)) THEN
          FILSG(PERE) = P
        ELSE
          FILSD(PERE) = P
        ENDIF
        FILSG(P) = 0
        FILSD(P) = 0
      ENDIF
      END

