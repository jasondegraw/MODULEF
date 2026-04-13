      SUBROUTINE GRADIW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RESOLUTION PAR GRADIENT CONJUGUE A PARTIR DU FICHIER DE
C        DONNEES CREE DE MANIERE CONVERSATIONNELLE PAR LE
C        PROGRAMME CNVGRA
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,NOMPRO*20,TYPESD*4
C      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      DOUBLE PRECISION DM(*)
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVGRA(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END' ) THEN
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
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
C        ------  PREPGC ET ...  ------
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINOPO)
         CALL TRUNIT (NFNOPO)
         CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
C
         CALL LECTU3(1,NDSM,NTY,ND)
         IF ( ND .EQ. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
         ELSE
            NFNDL1 = 0
            NINDL1 = 0
         END IF
C        ------  ASMAGC ET ...  ------
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
         CALL SDLEC2(M,NFTAE,'XTB2',IATAB2,LTAB2,TYPESD,NBTASD,NIVSD)
C
         NOT1    = M(IATAB2 + 11)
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
         NOT2    = M(IATAB2 + 14)
         CALL TUER('XTB2',M)
C        ------ CLIMGC ET ...  ------
         CALL LIBENT(IEBDCL)
         IF ( IEBDCL .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NIBDCL)
            CALL LIBENT(NCLRL)
            CALL TRUNIT (NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
         ELSE
            NFBDCL = 0
            NIBDCL = 0
            NCLRL  = 0
         END IF          
C           
C            CALL LIBCAR(NOMFIC)
C            CALL LIBENT(NIAMAT)
C            CALL TRUNIT (NFAMAT)    
C         CALL OUVRIS(NFAMAT,NOMFIC,'UNFORMATTED',0)

C        ------  RESOLUTION ET ... ------
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBS)
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C        ------  IMB  ------
         CALL LIBENT(IMPRB)
C
C APPEL DU MODULE PREPGC  = > S.D. AMAT INCOMPLETE PAS DE MATRICE A
C ----------------------
         NCODST = 1
C        CALL LIBENT(NCODST)
         NTAMAT = 0
         NFAMAT = 0
         NIAMAT = 0
         CALL PREPGC(M,ND,NCODST,NTY,NCLRL,NFBDCL,NIBDCL,NFNDL1,NINDL1,
     +                 NFNOPO,NINOPO,NFAMAT,NIAMAT,NTAMAT,LAMAT)
         CALL TUERSD(M,'NOPO',NINOPO,1)
C
C APPEL DU MODULE ASMAGC  = > S.D. AMAT AVEC A MATRICE ASSEMBLEE MORSE
C ------------------------
         CALL ASSAMA(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFAMAT,NIAMAT,
     +                 NFAMAT,NIAMAT)
C
C APPEL DU MODULE ASMEBV  = > S.D. B (SECONDS MEMBRES ASSEMBLES)
C ----------------------
         NCODSB  = -1
         NFB     = 0
         NIB     = NIBS
         NTB     = 0
         CALL ASEMBV(M,NOT2,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +                 NFB,NIB,NTB)
         CALL TUERSD(M,'TAE ',NITAE,1)
C         IF(1.EQ.1) STOP
C
C APPEL DU MODULE CLIMGC  = > S.D AMAT ET B MODIFIEES PAR CONDITIONS
C ----------------------     AUX LIMITES . D.L BLOQUES
         IF ( IEBDCL .EQ. 1 ) THEN
            NIVO    = 3
            VTG     = 1.
            CALL CLIMGC(M,NIVO,VTG,NFNDL1,NINDL1,NFAMAT,NIAMAT,NFB,NIB,
     +                 NFBDCL,NIBDCL,NFAMAT,NIAMAT,NFB,NIB)
         END IF
C
C LECTURE DU NUMERO DE LA METHODE
C -------------------------------
         NOMTAO = ICHAR4('NULL')
         CALL LIBENT(IEMETH)
         IF ( IEMETH .EQ. 0 ) THEN
C        ---  APPEL DU MODULE SIMPGC  ---
            CALL LIBRSP(EPS)
            CALL SIMPGC(M,EPS,NOMTAO,NCLRL,NFBDCL,NIBDCL,NFNDL1,NINDL1,
     +                 NFB,NIB,NFAMAT,NIAMAT,NFBS,NIBS)
         ELSE IF ( IEMETH .EQ. 1 ) THEN
C        ---  APPEL DU MODULE SSORGC  ---
            CALL LIBRSP(EPS)
            CALL LIBRSP(OMEGA)
            CALL SSORGC(M,OMEGA,EPS,NOMTAO,NCLRL,NFBDCL,NIBDCL,
     +                  NFNDL1,NINDL1,NFB,NIB,NFAMAT,NIAMAT,NFBS,NIBS)
         ELSE IF (IEMETH.EQ.2 .OR. IEMETH.EQ.3 .OR.
     +            IEMETH .EQ. 5 .OR. IEMETH .EQ. 6 ) THEN
C        ---  APPEL DES MODULES FAINGC,CCAMAT,ICHRGC ---
            CALL LIBENT(NFACTO)
            IF (IEMETH .EQ. 5 .OR. IEMETH .EQ. 6) THEN
                CALL LIBENT(NIVEAU)
            ELSE
                NIVEAU = 0
            END IF
C
            NFAMAC = 0
            NIAMAC = 1
            CALL LIBENT(IECOMP)
            CALL LIBRSP(RAPORT)
            CALL FANIGC(M,NIVEAU,NFACTO,NFAMAT,NIAMAT,NFAMAC,NIAMAC,
     S                  NBPIVO)
            IF (IECOMP.EQ.1) THEN
               CALL CCAMAT(M,RAPORT,NFAMAC,NIAMAC,NFAMAC,NIAMAC)
            END IF
            CALL LIBRSP(EPS)
            CALL ICHRGC(M,EPS,NOMTAO,NCLRL,NFBDCL,NIBDCL,NFNDL1,NINDL1,
     +                  NFB,NIB,NFAMAC,NIAMAC,NFAMAT,NIAMAT,NFBS,NIBS)
         ELSE IF ( IEMETH .EQ. 4 ) THEN
C        ---  APPEL DU MODULE GCDIAG  ---
            CALL LIBRSP(EPS)
            CALL GCDIAG(M,EPS,NOMTAO,NFNDL1,NINDL1,NFB,NIB,NFAMAT,NIAMAT
     +                  ,NFBS,NIBS)
         END IF
C
C  IMPRESSION DE LA SOLUTION
C  -------------------------
         CALL IMB(M,NFBS,NIBS,IMPRB)
         CLOSE(NFDATA)
         CLOSE(NFNOPO)
         IF ( ND .EQ. 0 ) CLOSE(NFNDL1)
         IF ( IEBDCL .EQ. 1 ) CLOSE(NFBDCL)
         CLOSE(NFTAE)
         CLOSE(NFBS)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F'.OR. NOMPRO(1:3) .EQ. 'END' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
C 100 FORMAT(1X,62('*')/' EXECUTING OF CONJUGATE GRADIENT',             #GB
C    + ' SOLUTION WITH SEQUENTIAL FILES'/1X,62('*')/)                   #GB
C 110 FORMAT(' %% ERROR GRADIW: WRONG RESPONSE - TRY AGAIN')            #GB
C 140 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 150 FORMAT('  ** ERROR GRADIW : NO STIFFNESS !',/,                    #GB
C    +       '                    NO LINEAR COMBINATION !',/,           #GB
C    +       '       VERIFY YOUR D.S. TAE ')                            #GB
C 160 FORMAT(' -- NUMBER OF THE LINEAR COMBINATION TO PROCESS ( < ',I3  #GB
C    +           ,' )' )                                                #GB
C 300 FORMAT(' --PRINT PARAMETER FOR EXECUTION ? ')                     #GB
C
  100 FORMAT(1X,66('*')/' APPEL DE LA RESOLUTION',                      #F
     + ' GRADIENT CONJUGUE AVEC FICHIERS SEQUENTIELS'/1X,66('*')/)      #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  150 FORMAT('  ** ERREUR GRADIW : PAS DE RIGIDITE !',/,                #F
     +       '                     PAS DE COMBINAISON LINEAIRE !',/,    #F
     +       '       VERIFIEZ VOTRE S.D TAE ')                          #F
  160 FORMAT(' -- NUMERO DE LA COMBINAISON LINEAIRE A TRAITER ( < ',I3  #F
     +           ,' )' )                                                #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')        #F
C
       END
