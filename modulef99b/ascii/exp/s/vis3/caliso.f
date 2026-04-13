      SUBROUTINE CALISO(IEQUI,NEQUI,OPTION,VALEUR,VALMAX,VALMIN,VMIN,
     +               VMAX,VAL2)
C *********************************************************************
C     BUT : CALCULER LES ISOVVALEURS LORS DU TRACE
C     -----
C           SUBROUTINE COMMUNE A TRMCIS TRTEIS
C     EN ENTREE :
C     ----------
C           IEQUI : TYPE DU TRACER : 1 ENTRE MIN ET MAX
C                                    2 TRACER NEQUI VALEURS DONNEES
C                                        EXPLICITEMENT
C                                    3 ENTRE MIN ET MAX DONNEE
C           NEQUI NOMBRE D'ISO
C           OPTION : OPTION DE DESSIN : -1 AU TRAIT FIXE
C                                        0 AU TRAITS COULEURS
C                                        1 REMPLISSAGE
C           VALMAX : VALEUR MAXIMUN DE LA FONCTION
C           VALMIN : VALEUR MINIMUN DE LA FONCTION
C           VALEUR : TABLEAU DES NEQUI ISOVALEURS
C
C     EN SORTIE :
C     -----------
C            VALEUR : TABLEAU DES NEQUI ISOVALEURS
C            VMIN : VALEUR MINIMALE DES ISO
C            VMAX : VALEUR MAXIMUN DES ISO
C            VAL2 : VARIABLE INTERMEDIAIRE
C *********************************************************************
C       PROGRAMMEUR : B. MULLER DECEMBRE 87
C *********************************************************************
      REAL  VALEUR(*)
      INTEGER OPTION
      IF ( IEQUI .EQ. 1 ) THEN
         VMIN = VALMIN
         IF (OPTION .GT .0) THEN
           VMAX = VALMAX
           VDIFF = ( VMAX - VMIN ) /  (NEQUI - 1)
           VALEUR(NEQUI)=VMAX
         ELSE
           VMAX = VALMAX
C          POUR TRACER UN PEU DE L'ISO MAXI ON BAISSE LA VALEUR MAXI
           VDIFF = ( VMAX - VMIN ) / MAX(NEQUI,20)
C          BAISSE LE LA VALEUR MAXI 
           VALEUR(NEQUI)=VMAX-VDIFF/10.
           VDIFF = ( VMAX - VMIN ) / (NEQUI -1)
           VMAX = VMAX + VDIFF
         ENDIF
         DO 1 J=1,NEQUI-1
            VALEUR(J) = VMIN + VDIFF *  (J - 1)
    1    CONTINUE
         IF ( NEQUI .GE. 2 ) VAL2 = VALEUR(2)
      ELSE IF ( IEQUI .EQ. 2 ) THEN
         VMIN = VALEUR(1)
         DIFF = (VALEUR(NEQUI) -VALEUR(1))/NEQUI
         VMAX = VALEUR(NEQUI) + DIFF
         IF ( NEQUI .GE. 2 ) VAL2 = VALEUR(2)
      ELSE IF ( IEQUI .EQ. 3 ) THEN
         VMIN = VALEUR(1)
         VMAX = VALEUR(2)
         VAL2 = VALEUR(2)
         IF (OPTION .GT .0) THEN
           VDIFF = ( VMAX - VMIN ) /  NEQUI
         ELSE
           VDIFF = ( VMAX - VMIN ) /  (NEQUI -1)
           VMAX = VMAX + VDIFF
         ENDIF
         DO 2 J=1,NEQUI
            VALEUR(J) = VMIN + VDIFF * ( J - 1 )
    2    CONTINUE
      END IF
      END
