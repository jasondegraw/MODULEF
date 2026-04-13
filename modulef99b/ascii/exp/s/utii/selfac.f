      SUBROUTINE SELFAC(ISELFA,GEO4,IPF,*)
C ======================================================================
C BUT : VOIRE SI UNE FACE ES SELECTIONNEE POUR ETRE DESSINEE
C ======================================================================
C ENTREE :
C    ISELFA  :
C     ISELFA(1) = 0  --> TOUTES LES REFERENCES
C               = -1 --> SEULES LES FACES REFERENCEES
C               = -2 --> SEULES LES FACES SANS REFERENCES
C               > 0  -->  NOMBRE DE NUMERO DE REFERENCE A DESSINER
C                : ALORS :
C     ISELFA(2:ISELFA(1)+1) NUMERO DES REFERENCES A DESSINER
C     GEO4
C     IPF : POINTEUR DANS GEO4 SUR LA FACE ( SUR NBRAR )
C
C RETOUR NORMAL SI ELLE DOIT ETRE DESSINEE
C RETOUR *1 SINON
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA 1988
C ======================================================================
C
      INTEGER ISELFA(*),GEO4(*)
C
      ISELF = ISELFA(1)
C
      IF ( ISELF .EQ. 0 ) RETURN
C
      NBRAR = GEO4(IPF)
      NREFA = GEO4(IPF+NBRAR+1)
      IF ( ISELF .EQ. -1 ) THEN
         IF ( NREFA .NE. 0 ) RETURN
         RETURN 1
      ELSE IF ( ISELF .EQ. -2 ) THEN
         IF ( NREFA .EQ. 0 ) RETURN
         RETURN 1
      ELSE
         DO 1 I = 2 , ISELF+1
            IF ( ISELFA(I) .EQ. NREFA ) RETURN
    1    CONTINUE
C
         RETURN 1
      ENDIF
C
      END
