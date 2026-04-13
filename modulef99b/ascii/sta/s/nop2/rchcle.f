      SUBROUTINE RCHCLE(C,MAXT,CLES,FILSG,FILSD,RACINE,P,PERE)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECHERCHE UNE CLE DANS UN ARBRE BINAIRE DE RECHERCHE.
C ---
C
C IN :
C --
C C      : CLE A RECHERCHER.
C MAXT   : TAILLE MAXIMALE DE L'ARBRE.
C CLES   : TABLEAU DES CLES DE L'ARBRE.
C FILSG  : TABLEAU DU CHAINAGE DES FILS GAUCHES / DES PLACES VIDES.
C FILSD  : TABLEAU DU CHAINAGE DES FILS DROITS.
C RACINE : POINTEUR SUR LA RACINE DE L'ARBRE.
C
C OUT :
C ---
C P      : POINTEUR SUR LA CLE C / 0 SI LA CLE N'EST PAS TROUVEE.
C PERE   : POINTEUR SUR LE PERE DE LA CLE C / 0 SI L'ARBRE EST VIDE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER C,MAXT,CLES(MAXT),FILSG(MAXT),FILSD(MAXT),RACINE,P,PERE
      LOGICAL TROUVE

      P = RACINE
      PERE = 0
      TROUVE = .FALSE.
10    CONTINUE
        IF ((.NOT.TROUVE) .AND. (P.NE.0)) THEN
          IF (CLES(P) .EQ. C) THEN
            TROUVE = .TRUE.
          ELSE IF (CLES(P) .GT. C) THEN
            PERE = P
            P = FILSG(P)
          ELSE
            PERE = P
            P = FILSD(P)
          ENDIF
          GOTO 10
        ENDIF
      END

