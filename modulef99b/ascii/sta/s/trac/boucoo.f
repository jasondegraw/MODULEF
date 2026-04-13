      SUBROUTINE BOUCOO(NOMCOO,REF,NEWCOO,COOR,REFP,NBPOI,NBPOCO)
      CHARACTER*(*) NOMCOO
      INTEGER NBPOI,REF,NBPOCO,REFP(NBPOI)
      REAL NEWCOO,COOR(3,NBPOI)
C ======================================================================
C BUT: METTRE UNE COORDONNEES A UNE VALEUR DONNEE
C ======================================================================
C ENTREE:
C     NOMCOO : 'X' OU 'Y' OU 'Z'
C     REF    : SELECTION SUR LA REFERENCE
C     NEWCOO : NOUVELLE COORDONNEES
C     NBPOI = NOMBRE DE POINTS DU MAILLAGE
C     COOR = GEO6
C     REFP = GEO7
C SORTIE :
C     COOR: MIS A JOUR
C     NBPOCO : NOMBRE DE POINTS CONCERNES
C ======================================================================
C     A.GOLGOLAB INRIA SEPT 1989
C ======================================================================
C
      NBPOCO = 0
C
      IF ( NOMCOO .EQ. 'X' ) THEN
         INDICE = 1
      ELSE IF ( NOMCOO .EQ. 'Y' ) THEN
         INDICE = 2
      ELSE
         INDICE = 3
      ENDIF
C
      DO 1 I = 1 , NBPOI
         IF ( REFP(I) .EQ. REF ) THEN
C           --- POINT CONCERNE ---
            COOR(INDICE,I) = NEWCOO
            NBPOCO = NBPOCO + 1
         ENDIF
    1 CONTINUE
      END
