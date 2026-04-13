      SUBROUTINE FRONTW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE PREPAF , FRONT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20,TYPESD*4
      LOGICAL ITEST,ISORT
      DIMENSION M(*),NN(32)
      DOUBLE PRECISION DM(*)
C
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVFRO(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE (IMPRIM,300)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         CALL LIBCAR(NOMFIC)
         NFMAIL = 11
         CALL LIBENT(NIMAIL)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
         CALL SDLEC2(M,NFMAIL,':XTB',IATAB2,LONG2,OUINON,NBTA1,NIVSD)
         CALL TUER(':XTB',M)
         READ (NFMAIL) LE,(NN(I),I=1,2)
         NOE = NN(2)
         CALL LECTU3(1,NDSM,NTY,ND)
         NFNDL1 = 0
         NINDL1 = 0
         IF ( ND .EQ. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFNDL1 = 33
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C
         CALL LIBCAR(NOMFIC)
         NFTAE   = 13
         CALL LIBENT(NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
         CALL SDLEC2(M,NFTAE,'XTB2',IATAB2,LTAB2,TYPESD,NTABSD,NIVSD)
         NOT1   = M(IATAB2 + 11)
         IF (NOT1 .EQ.0) THEN
           NOCOMB = M(IATAB2+12)
           IF (NOCOMB .EQ. 0) THEN
             WRITE(IMPRIM,150)
             CALL ARRET(150)
           ENDIF
           IF (M(IATAB2+13) .EQ. 1) THEN
             NOT1 = 1
           ELSE
   10         WRITE(IMPRIM,160) M(IATAB2+13)+1
              CALL LIBENT(NOT1)
              IF (NOT1 .LT. 1 .OR. NOT1 .GT. M(IATAB2+13)) THEN
               WRITE(IMPRIM,110)
               GOTO 10
              ENDIF
           ENDIF
         ENDIF
         NOT2   = M(IATAB2 + 14)
         CALL TUER('XTB2',M)
C
         NFBDCL = 0
         NIBDCL = 0
         CALL LIBENT(IEBDCL)
         IF ( IEBDCL .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFBDCL  = 16
            CALL LIBENT(NIBDCL)
            CALL TRUNIT (NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C
C        ------  RESOLUTION ET ... ------
         CALL LIBCAR(NOMFIC)
         NFBS  = 26
         CALL LIBENT(NIBS)
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C        ------  IMB  ------
         CALL LIBENT(IMPRB)
         CALL LIBENT(NF)
         IALF = 0
         CALL READRE(1,'::LF',IALF,NF,M,NSORTI)
C
         CALL TRUNIT (NFFRON)
         CALL OUVRIS(NFFRON,' ','SCRATCH,UNFORMATTED',0)
         LFRON=NOE
         CALL TRUNIT (NFGAUS)
         CALL OUVRIS(NFGAUS,' ','SCRATCH,UNFORMATTED',0)
         EPS=1.E-12
         COEF=1.E+30
         NTBS=0
         CALL PREPAF(M,NFMAIL,NIMAIL,NFFRON,LFRON,NF,M(IALF))
         CALL FRONT(M,NFFRON,NFTAE,NITAE,NFTAE,NITAE,
     +                NFGAUS,NFBDCL,NIBDCL,NFBS,NIBS,NTBS,
     +                NFNDL1,NINDL1,NF,M(IALF),NOT1,NOT2,
     +                NDSM,EPS,COEF)
         CALL TUERSD(M,'TAE ',NITAE,1)
C
C  IMPRESSION DE LA SOLUTION
C  -------------------------
         CALL IMB(M,NFBS,NIBS,IMPRB)
         CLOSE(NFDATA)
         CLOSE(NFMAIL)
         IF (ND.EQ.0) CLOSE(NFNDL1)
         IF (IEBDCL.EQ.1) CLOSE(NFBDCL)
         CLOSE(NFTAE)
         CLOSE(NFBS)
         CALL LIBCOM('RETOUR')
      ELSE IF (NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GOTO 1   
C
C 100 FORMAT(1X,65('*')/' EXECUTION OF THE FRONTAL SOLUTION',           #GB
C    + ' METHOD WITH SEQUENTIAL FILES'/1X,65('*')/)                     #GB
C 110 FORMAT(' %% WRONG RESPONSE')                                      #GB
C 140 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 150 FORMAT('  ** ERROR FRONTW : NO STIFFNESS !',/,                    #GB
C    +       '                    NO LINEAR COMBINATION !',/,           #GB
C    +       '     VERIFY YOUR D.S. TAE ')                              #GB
C 160 FORMAT(' -- NUMBER OF THE LINEAR COMBINATION TO PROCESS ( < ',I3  #GB
C    +           ,' )' )                                                #GB
C 300 FORMAT(' -- PRINT PARAMETER FOR THE EXECUTION ? ')                #GB
C
  100 FORMAT(1X,65('*')/' APPEL DE LA RESOLUTION',                      #F
     + ' METHODE FRONTALE AVEC FICHIERS SEQUENTIELS'/1X,65('*')/)       #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  150 FORMAT('  ** ERREUR FRONTW : PAS DE RIGIDITE !',/,                #F
     +       '                     PAS DE COMBINAISON LINEAIRE !',/,    #F
     +       '       VERIFIEZ VOTRE S.D TAE ')                          #F
  160 FORMAT(' -- NUMERO DE LA COMBINAISON LINEAIRE A TRAITER ( < ',I3  #F
     +           ,' )' )                                                #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')        #F
C
      END
