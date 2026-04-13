      SUBROUTINE GAUSPW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE PREPAC , ASSMUA , ASEMBV , CLIMPC , GAUSPC , DRGAPC , IMB
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      CHARACTER*72 NOMFIC,NOMPRO*20,TYPESD*4
      DIMENSION M(*)
      DOUBLE PRECISION DM(*)
C
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVGAC(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END' ) THEN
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
C        ------  PREPAC ET ...  ------
         CALL LIBCAR(NOMFIC)
         NFMAIL = 11
         CALL LIBENT(NIMAIL)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LECTU3(1,NDSM,NTY,ND)
         NFNDL1 = 0
         NINDL1 = 0
         IF ( ND .EQ. 0 ) THEN
C        ------  INITIALISATION COMMON ALNDL1 POUR PREPAC  -----
            CALL LIBCAR(NOMFIC)
            NFNDL1 = 33
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
            NNPSEG = 10000
            NENDL1 = 0
            NNDL1  = 0
            IANDL1 = 0
            LNDL1  = 0
         END IF
C        ------  ASSMUA ET ...  ------
         CALL LIBCAR(NOMFIC)
         NFTAE   = 13
         CALL LIBENT(NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
C        ------ CLIMPC ET ...  ------
         NFBDCL = 0
         NIBDCL = 0
         NCLRL  = 0
         CALL LIBENT(IEBDCL)
         IF ( IEBDCL .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFBDCL  = 16
            CALL LIBENT(NIBDCL)
            CALL LIBENT(NCLRL)
            CALL TRUNIT (NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C
         CALL LIBCAR(NOMFIC)
         NFBS  = 26
         CALL LIBENT(NIBS)
          CALL TRUNIT (NFBS)
          CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C
C        ------  IMB  ------
C
         CALL LIBENT(IMPRB)
      CALL SDLEC2(M,NFTAE,'XTB2',IATAB2,LTAB2,TYPESD,NTABSD,NIVSD)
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
   10      WRITE(IMPRIM,160) M(IATAB2+13)+1
           CALL LIBENT(NOT1)
           IF (NOT1 .LT. 1 .OR. NOT1 .GT. M(IATAB2+13)) THEN
             WRITE(IMPRIM,110)
             GOTO 10
           ENDIF
        ENDIF
      ENDIF
      NOT2    = M(IATAB2 + 14)
      CALL TUER('XTB2',M)
C
C
C APPEL DU MODULE PREPAC  = > S.D. MUA INCOMPLETE PAS DE MATRICE A
C ----------------------
         NNOMAX = 0
         NCODST=-1
         WRITE(IMPRIM,161) NCODST
         NFMUAE = 0
         NIMUAE = 1
         NTMUA  = 0
         NFMUAS = 0
         NIMUAS = 2
       CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NIMAIL,
     +           NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAE,NIMUAE,NTMUA,LBDP,
     +           LBDPDL,LNDLMU,LLA,LLB)
C
C APPEL DU MODULE ASSMUA = > S.D. MUA AVEC A MATRICE ASSEMBLEE PROFIL
C ----------------------
         CALL ASSMUA(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFMUAE,NIMUAE,
     +           NFMUAS,NIMUAS)
C
C APPEL DU MODULE ASEMBV  = > S.D. B (SECONDS MEMBRES ASSEMBLES)
C ----------------------
         NCODSB  = -1
         NFB     = 0
         NIB     = NIBS
         NTB     = 0
         CALL ASEMBV(M,NOT2,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +                 NFB,NIB,NTB)
C
C APPEL DU MODULE CLIMPC  = > S.D MUA ET B MODIFIEES PAR CONDITIONS
C ---------------------      AUX LIMITES . D.L BLOQUES
         IF ( IEBDCL .EQ. 1 ) THEN
            NIVO    = 3
           VTG     = 1.
            CALL CLIMPC(M,NIVO,VTG,NFNDL1,NINDL1,NFMUAS,NIMUAS,NFB,
     +     NIB, NFBDCL,NIBDCL,NFMUAS,NIMUAS,NFB,NIB)
         END IF
C
C
        EPS=1.E-6
         NENTRE=0
C
C APPEL DES MODULES GAUSPC ET DRGAPC = > FACTORISATION DE GAUSS-
C  MATRICE NON SYMETRIQUE ASSEMBLEE DANS SD MUA
C ---------------------     
        CALL GAUSPC(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUAS,NIMUAS,
     + NFMUAS,NIMUAS,NRETOU)
C
         NIVEAU = 2
        CALL DRGAPC(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFMUAS,NIMUAS,
     + NFB,NIB,NFBDCL,NIBDCL,NFBS,NIBS)
C
C  IMPRESSION DE LA SOLUTION
C  -------------------------
        IF(ND .EQ. 0) THEN
          CALL IMBND0(M,M,M,M,NFMAIL,NIMAIL,NFBS,NIBS,IMPRB)
          CLOSE(NFNDL1)
        ELSE
          CALL IMB(M,NFBS,NIBS,IMPRB)
        END IF
        CLOSE(NFDATA)
        CLOSE(NFMAIL)
        IF ( IEBDCL .EQ. 1 ) CLOSE(NFBDCL)
        CLOSE(NFTAE)
          CLOSE(NFBS)
           CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:3) .EQ. 'END' ) THEN
        RETURN
      ELSE
        WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
C 100 FORMAT(1X,38('*')/' EXECUTING THE GAUSS   ',                      #GB
C    + ' SOLUTION METHOD '/1X,38('*')/)                                 #GB
C 110 FORMAT(' %% ERROR GAUSPW: WRONG RESPONSE - TRY AGAIN')            #GB
C 140 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 150 FORMAT('  ** ERROR GAUSPW : NO STIFFNESS !',/,                    #GB
C    +       '                    NO LINEAR COMBINATION !',/,           #GB
C    +       '     VERIFY YOUR D.S. TAE ')                              #GB
C 160 FORMAT(' -- NUMBER OF THE LINEAR COMBINATION TO PROCESS ( < ',I3  #GB
C    +           ,' )' )                                                #GB
C 161 FORMAT(' -- NCODST = ',I6,'GAUSS METHOD NON SYMMETRIC MATRCE')    #GB
C 300 FORMAT(' -- PRINT PARAMETER FOR THE EXECUTION ? ')                #GB
C
  100 FORMAT(1X,42('*')/' APPEL DE LA RESOLUTION',                      #F
     + ' METHODE DE GAUSS '/1X,42('*')/)                                #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  150 FORMAT('  ** ERREUR GAUSPW : PAS DE RIGIDITE !',/,                #F
     +       '                     PAS DE COMBINAISON LINEAIRE !',/,    #F
     +       '       VERIFIEZ VOTRE S.D TAE ')                          #F
  160 FORMAT(' -- NUMERO DE LA COMBINAISON LINEAIRE A TRAITER ( < ',I3  #F
     +           ,' )' )                                                #F
  161 FORMAT(' -- NCODST = ',I6,'RESOLUTION PAR GAUSS MATRICE',         #F
     + ' NON SYMETRIQUE')                                               #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')        #F
C
      END

