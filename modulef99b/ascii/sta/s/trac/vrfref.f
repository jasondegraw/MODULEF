      SUBROUTINE VRFREF(NUM,ISELFA,*)
C ======================================================================
C BUT : VOIRE SI UNE REFERENCE EST SELECTIONNEE POUR ETRE DESSINEE
C ======================================================================
C ENTREE :
C    ISELFA  :
C     ISELFA(1) = 0  --> TOUTES LES REFERENCES
C               = -1 --> SEULES LES FACES REFERENCEES
C               = -2 --> SEULES LES FACES SANS REFERENCES
C               > 0  -->  NOMBRE DE NUMERO DE REFERENCE A DESSINER
C                : ALORS :
C     ISELFA(2:ISELFA(1)+1) NUMERO DES REFERENCES A DESSINER
C     NUM  : NUMERO A VERIFIER
C
C RETOUR NORMAL SI ELLE DOIT ETRE DESSINEE
C RETOUR *1 SINON
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      INTEGER ISELFA(*)
C
      ISELF = ISELFA(1)
C
      IF ( ISELF .EQ. 0 ) RETURN
C
      IF ( ISELF .EQ. -1 ) THEN
         IF ( NUM .NE. 0 ) RETURN
         RETURN 1
      ELSE IF ( ISELF .EQ. -2 ) THEN
         IF ( NUM .EQ. 0 ) RETURN
         RETURN 1
      ELSE
         DO 1 I = 2 , ISELF+1
            IF ( ISELFA(I) .EQ. NUM ) RETURN
    1    CONTINUE
C
         RETURN 1
      ENDIF
C
      END
