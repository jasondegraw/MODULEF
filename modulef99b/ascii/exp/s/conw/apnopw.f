      SUBROUTINE APNOPW(M,FFRONT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    APPEL DE APNOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      EXTERNAL FFRONT
      DIMENSION M(*)
C
      CHARACTER*72 NOMFIC,NOMPRO*20,NTITRE
      INTEGER FMT
C
      IMPRIM = IINFO('IMPRIMANTE')
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         WRITE (IMPRIM,120)
         CALL LIBMAJ(NOMPRO)
         CALL TITRE(NOMPRO)
         CALL CNVAPN(M,NOMFIC)
C     ------  LE FICHIER DES DONNEES EXISTE  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END' ) THEN
    2    CONTINUE
         WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         REWIND NFDATA
         CALL LECTEU(NFDATA)
         CALL LIBMAJ(NTITRE)
         CALL TITRE(NTITRE)
         CALL APNOPO(M,M,FFRONT)
         CLOSE(NFDATA)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:3) .EQ. 'END' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
C     ------ INCLUDE FORMAT STATEMENTS ------
C
C 100 FORMAT(/1X,16('*')/' EXECUTING APNOPO : ( 2D MESH ) '/1X,         #GB
C    +       16('*')/)                                                  #GB
C 110 FORMAT(' %% ERROR APNOPW : WRONG RESPONSE - TRY AGAIN '/)         #GB
C 120 FORMAT(' -- TITLE OF THE JOB ( 72 CHARACTERES AT MOST ) ? ')      #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---'/)   #GB
C 140 FORMAT(' -- NAME OF THE DATA FILE ? ')                            #GB
C
  100 FORMAT(1X,15('*')/' APPEL DE APNOPO : ( MAILLAGE 2D ) '/1X,       #F
     +       15('*')/)                                                  #F
  110 FORMAT(' %% ERREUR APNOPW : REPONSE INCORRECTE '/)                #F
  120 FORMAT(' -- TITRE DU TRAVAIL ( 20 CARACTERES AU PLUS ) ? ')       #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)     #F
  140 FORMAT(' -- NOM DU FICHIER DE COMMANDES ? ')                      #F
C
      END
