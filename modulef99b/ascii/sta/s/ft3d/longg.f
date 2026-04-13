      INTEGER FUNCTION LONGG(STRING)
      CHARACTER *(*) STRING
C     SUPRIME LES BLANCS DE GAUCHE ET DE DROITE ET CADRE LA CHAINE 
C     A GAUCHE
C     EN IN:
C       STRING = CHAINE A TRAITER
C     EN OUT:
C       STRING = CHAINE CADRE A GAUCHE ET SANS BLANCS AU BOUT A DROITE
C       LONG   = NOMBRE DE CARACTERES DE STRING APRES TRAITEMENT 
C===================================================================
      INTEGER DEB,FIN,I,L,K

      DO 3 FIN=LEN(STRING),1,-1
        IF(STRING(FIN:FIN).NE.' ')THEN
          DO 2 DEB=1,FIN
            IF(STRING(DEB:DEB).NE.' ')THEN
              L=FIN-DEB+1
              LONGG=L
              IF(DEB.NE.1)THEN
                DO 1 I=1,L
                  K=DEB+I-1
                  STRING(I:I)=STRING(K:K)
 1              CONTINUE
              ENDIF
              IF(L.LT.LEN(STRING))STRING(L+1:)=' '
              RETURN
            ENDIF
 2        CONTINUE
        ENDIF
 3    CONTINUE
      LONGG=0
      END


