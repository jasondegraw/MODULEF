      SUBROUTINE APNO3W(M,XYZ23,XYZ33,F2D3D)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    APPEL DE APNOP3
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,NOMPRO*20,NTITRE*80
      DIMENSION M(*)
      EXTERNAL XYZ23,XYZ33,F2D3D
C
      IMPRIM = IINFO('I')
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
          CALL CNVAP3(M,NOMFIC)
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
         CALL APNOP3(M,M,XYZ23,XYZ33,F2D3D)
         CLOSE(NFDATA)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:3) .EQ. 'END' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1 
C
  100 FORMAT(1X,15('*')/' APPEL DE APNOP3 : ( MAILLAGE 3D ) '           #F
     +      /1X,15('*')/)                                               #F
  110 FORMAT(' %% ERREUR APNO3W : REPONSE INCORRECTE '/)                #F
  120 FORMAT(' -- TITRE DU TRAVAIL ( 20 CARACTERES AU PLUS ) ? ')       #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)     #F
  140 FORMAT(' -- NOM DU FICHIER DE COMMANDES ? ')                      #F
C
C 100 FORMAT(1X,15('*')/' EXECUTING APNOP3: ( 3D MESH ) '/1X,           #GB
C    +       15('*')/)                                                  #GB
C 110 FORMAT(' %% ERROR APNO3W : WRONG RESPONSE - TRY AGAIN '/)         #GB
C 120 FORMAT(' -- TITLE OF THE JOB ( 20 CHARACTERES AT MOST ) ? ')      #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---'/)   #GB
C 140 FORMAT(' -- NAME OF THE DATA FILE ? ')                            #GB
C
      END  
