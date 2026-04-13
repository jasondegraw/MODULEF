      SUBROUTINE AFFPRO(M,NO5E,NUMP0,NUMP1,NP1,COOS,COOE,NBFRON,NNFRON,
     +              NELEM,FONINT,FFRONT)
C *********************************************************************
C     BUT : UTILITAIRE PERMETTANT DE PRENDRE EN COMPTE LES FRONTIERES
C           COURBES LORS DE L'AFFINAGE LOCAL
C *********************************************************************
      LOGICAL FONINT
      EXTERNAL FFRONT
      DIMENSION COOS(2,*),COOE(2,*),NO5E(*),NNFRON(*),M(*)
  100 FORMAT(' ** ERREUR AFFPRO : LES ELEMENTS DOIVENT ETRE DES',
     +  ' TRIANGLES OU DES QUADRANGLES !'/' TYPE DE L''ELEMENT = ',I6)
      NCGE = NO5E(1)
      IF (NCGE .EQ. 4 ) THEN
         IPOIN = 9
      ELSE IF (NCGE .EQ. 3 ) THEN
         IPOIN = 8
      ELSE
         IMPRIM = IINFO('I')
         WRITE(IMPRIM,100)
         CALL ARRET(100)
      ENDIF
      IF (NO5E(2) .GT. 0 .AND. NBFRON .NE. 0) THEN
         IF (NO5E(IPOIN) .EQ. 2) THEN
            NRARET=NO5E(IPOIN+NUMP0)
            IF (NRARET .NE. 0) THEN
               DO 101 IFRON = 1 , NBFRON
                 IF (NNFRON(IFRON) .EQ. NRARET) THEN
                    CALL PROJEC(M,X,Y,COOE(1,NUMP0),COOE(2,NUMP0),
     +                          COOE(1,NUMP1),COOE(2,NUMP1),
     +                          COOS(1,NP1),COOS(2,NP1),NRARET,
     +                          NUMP0,NELEM,FONINT,FFRONT)
                    COOS(1,NP1) = X
                    COOS(2,NP1) = Y
                  ENDIF
  101          CONTINUE
            ENDIF
         ENDIF
      ENDIF
      END
