      SUBROUTINE COFOMW(M,DM)
      CHARACTER*72 NOMFIC,TITRE*80,OUINON*4,NOMPRO*20
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL CONVERSATIONNEL DE COFORC ET COMILI DANS CET ORDRE !
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P-L GEORGE     INRIA 84
C  ....................................................................
      LOGICAL ITEST,ISORT
      COMMON /UNITES/ LECTEW,IMPRIM,FILUNI(30)
      DIMENSION M(*)
      DOUBLE PRECISION DM(*)
C
      WRITE (IMPRIM,100)
C
C    NOM
C    ---
    1 WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  LES DONNEES SONT A CREER  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVFMI(M,NOMFIC)
C     ------  LE FICHIER DES DONNEES EXISTE  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END') THEN
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         REWIND NFDATA
C
C        APPEL DES MODULES
C        -----------------
         WRITE (IMPRIM,150)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         CALL LIBMAJ(TITRE)
         NFFORC = 15
         CALL LIBCAR(NOMFIC)
         CALL LECTU2(1,NIFORC,NTFORC)
         CALL TRUNIT (NFFORC)
         CALL OUVRIS(NFFORC,NOMFIC,'UNFORMATTED',0)
         NFMILI = 14
         CALL LIBCAR(NOMFIC)
         CALL LECTU2(1,NIMILI,NTMILI)
         CALL TRUNIT (NFMILI)
         CALL OUVRIS(NFMILI,NOMFIC,'UNFORMATTED',0)
C
         CALL COFORC(M,NFFORC,NIFORC,NTFORC)
         CALL COMILI(M,NFMILI,NIMILI,NTMILI)
         CALL IMFORC(M,NFFORC,NIFORC,IMPRE)
         CALL IMMILI(M,NFMILI,NIMILI,IMPRE)
         CLOSE(NFDATA)
         CLOSE(NFMILI)
         CLOSE(NFFORC)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:3) .EQ. 'END') THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
C 100 FORMAT(1X,27('*')/' EXECUTING COFORC AND COMILI : ( DATA ) '      #GB
C    +      /1X,27('*')/)                                               #GB
C 110 FORMAT(' %% ERROR COFOMW : WRONG RESPONSE - TRY AGAIN')           #GB
C 140 FORMAT(' -- NAME OF DATA FILE (A) ?')                             #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 150 FORMAT(' -- PRINT PARAMETER OF THE D.S. ?')                       #GB
C
  100 FORMAT(1X,25('*')/' APPEL DE COFORC ET COMILI : ( DONNEES ) '     #F
     +      /1X,25('*')/)                                               #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES (A) ?')          #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  150 FORMAT(' -- PARAMETRE D''IMPRESSION DES SD ?')                    #F
C
      END
