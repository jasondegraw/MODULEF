      SUBROUTINE COLIBW(M,XM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    APPEL DE COLIBRI ( COLIB2 PAR CARTES DONNEES )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,NOMPRO*20,NTITRE*80
      DIMENSION M(*)
  100 FORMAT(1X,15('*')/' APPEL DE COLIBR : ( MAILLAGE 3D ) '
     +      /1X,15('*')/)
  200 FORMAT(1X,15('*')/' COLIBR RUNNING  : ( 3D MESH ) '/1X,
     +       15('*')/)
  110 FORMAT(' %% ERREUR COLIBW : REPONSE INCORRECTE '/)
  210 FORMAT(' %% ERROR COLIBW : NOT AVAILABLE ANSWER '/)
  120 FORMAT(' -- TITRE DU TRAVAIL ( 20 CARACTERES AU PLUS ) ? ')
  220 FORMAT(' -- TITLE OF THE JOB ( 20 CHARACTERES AT MOST ) ? ')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)
  230 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',
     +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---'/)
  140 FORMAT(' -- NOM DU FICHIER DE COMMANDES ? ')
  240 FORMAT(' -- NAME OF THE DATA FILE ? ')
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
      ILANG = IINFO('LANGUE')
C
    1 CONTINUE
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,230)
      ELSE
         WRITE (IMPRIM,130)
      END IF
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,220)
         ELSE
            WRITE (IMPRIM,120)
         END IF
          CALL LIBMAJ(NOMPRO)
          CALL TITRE(NOMPRO)
          IF ( ILANG.EQ.1 ) THEN
              WRITE (IMPRIM,240)
          ELSE
             WRITE (IMPRIM,140)
          END IF
          CALL LIBCAR(NOMFIC)
          CALL CNVCOL(M,NOMFIC)
C     ------  LE FICHIER DES DONNEES EXISTE  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END' ) THEN
    2    IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,240)
         ELSE
            WRITE (IMPRIM,140)
         END IF
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         REWIND NFDATA
         CALL LECTEU(NFDATA)
         CALL LIBMAJ(NTITRE)
         CALL TITRE(NTITRE)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LIBENT(NINOPO)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT(NFNOPO)
         CALL OUVRIS(NFNOPO,NOMFIC,'UNFORMATTED',0)
C        ---   APPEL DU MODULE   ---
         CALL COLIBR(M,NFNOPO,NINOPO)
         CLOSE(NFDATA)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:1) .EQ. 'END' ) THEN
         RETURN
      ELSE
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,210)
         ELSE
            WRITE (IMPRIM,110)
         END IF
      END IF
      GO TO 1
      END
