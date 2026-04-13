      SUBROUTINE SUPCLE(C,P,PERE,MAXT,CLES,FILSG,FILSD,VCLES,RACINE)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : SUPPRIME UNE CLE DANS UN ARBRE BINAIRE DE RECHERCHE.
C ---
C
C IN :
C --
C C      : CLE A SUPPRIMER.
C P      : POINTEUR SUR LA CLE C / 0 SI LA CLE N'EXISTE PAS.
C PERE   : POINTEUR SUR LE PERE DE LA CLE C / 0 SI L'ARBRE EST VIDE.
C MAXT   : TAILLE MAXIMALE DE L'ARBRE.
C CLES   : TABLEAU DES CLES DE L'ARBRE.
C
C IN / OUT :
C --------
C FILSG  : TABLEAU DU CHAINAGE DES FILS GAUCHES / DES PLACES VIDES.
C FILSD  : TABLEAU DU CHAINAGE DES FILS DROITS.
C VCLES  : TETE DE CHAINAGE DES PLACES VIDES DANS LE TABLEAU CLES.
C RACINE : POINTEUR SUR LA RACINE DE L'ARBRE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER C,P,PERE
      INTEGER MAXT,CLES(MAXT),FILSG(MAXT),FILSD(MAXT),VCLES,RACINE

      INTEGER N,Q,S
      
      IF (P .EQ. 0) THEN
        WRITE(*,*) 'ERREUR (SUPCLE) : LA CLE C N''EXISTE PAS !'
      ELSE
C------ P POINTE SUR LA CLE C A SUPPRIMER, PERE SUR SON PERE -----------
        IF (FILSG(P) .EQ. 0) THEN
          N = FILSD(P)
        ELSE IF (FILSD(P) .EQ. 0) THEN
          N = FILSG(P)
        ELSE
C-------- ON RACCROCHE C A LA CLE LA PLUS A GAUCHE DU SOUS-ARBRE DROIT -
          Q = FILSD(P)
          IF (FILSG(Q) .EQ. 0) THEN
            FILSG(Q) = FILSG(P)
            N = Q
          ELSE
            S = FILSG(Q)
10          CONTINUE
              IF (FILSG(S) .NE. 0) THEN
                Q = S
                S = FILSG(S)
                GOTO 10
              ENDIF
            FILSG(S) = FILSG(P)
            FILSG(Q) = FILSD(S)
            FILSD(S) = FILSD(P)
            N = S
          ENDIF
        ENDIF
        IF (PERE .EQ. 0) THEN
          RACINE = N
        ELSE IF (P .EQ. FILSG(PERE)) THEN
          FILSG(PERE) = N
        ELSE
          FILSD(PERE) = N
        ENDIF
        FILSG(P) = VCLES
        VCLES = P
      ENDIF

      END

