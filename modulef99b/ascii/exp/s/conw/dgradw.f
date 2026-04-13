      SUBROUTINE DGRADW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RESOLUTION PAR DGC A PARTIR DU FICHIER DE
C        DONNEES CREE DE MANIERE CONVERSATIONNELLE PAR LE
C        PROGRAMME CNVDGC
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,NOMPRO*20,TYPESD*4
      DIMENSION M(*)
      DOUBLE PRECISION DM(*)
      CHARACTER*4 NOMTA0
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVDGC(M,NOMFIC)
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
C TEST SUR L EXISTENCE DE AMAT
         CALL LIBENT(IEAMAT)
         IF ( IEAMAT .EQ. 1 ) THEN
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIAMAT)
         CALL TRUNIT (NFAMAT)
         CALL OUVRIS(NFAMAT,NOMFIC,'UNFORMATTED',0)
          ELSE 
         NFAMAT =0
         NIAMAT = 1
          END IF
C
         CALL LIBENT(IEBE)
         IF ( IEBE .EQ. 1 ) THEN
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBE)
         CALL TRUNIT (NFBE)
         CALL OUVRIS(NFBE,NOMFIC,'UNFORMATTED',0)
          ELSE
         CALL LIBENT(NDSM)
         NFBE =0
         NIBE = 1
            END IF
C        ------  PREPGC ET ...  ------
       IF(IEAMAT.NE.0 .AND. IEBE. NE.0) GO TO 20
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
      IF(IEAMAT.NE.0) GOTO20
C            
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NINOPO)
         CALL TRUNIT (NFNOPO)
         CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
C
         CALL LECTU2(1,NTY,ND)
         IF ( ND .EQ. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
         ELSE
            NFNDL1 = 0
            NINDL1 = 0
         END IF
 20      CALL LIBENT(IEBDCL)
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
C        ------  RESOLUTION ET ... ------

C
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIAMAC)
         CALL TRUNIT (NFAMAC)
         CALL OUVRIS(NFAMAC,NOMFIC,'UNFORMATTED',0)
C
C        NIVEAU, SIGMA, IECOMP, RAPORT, EPS
C        ----------------------------------
         CALL LIBENT(NIVEAU)
         CALL LIBRSP(SIGMA)
         CALL LIBENT(IECOMP)
         CALL LIBRSP(RAPORT)
         CALL LIBRSP(EPS)
C
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBS)
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C        ------  IMB  ------
         CALL LIBENT(IMPRB)
C
         IF(IEAMAT .EQ.0 .OR.IEBE.EQ.0) THEN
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
          END IF
          IF(NFAMAT.EQ.0) THEN
C
C
C APPEL DU MODULE PREPGC  = > S.D. AMAT INCOMPLETE PAS DE MATRICE A
C ----------------------
         NCODST = -1
         NTAMAT = 0
         CALL PREPGC(M,ND,NCODST,NTY,NCLRL,NFBDCL,NIBDCL,NFNDL1,NINDL1,
     +                 NFNOPO,NINOPO,NFAMAT,NIAMAT,NTAMAT,LAMAT)
         CALL TUERSD(M,'NOPO',NINOPO,1)
C
C APPEL DU MODULE ASMAGC  = > S.D. AMAT AVEC A MATRICE ASSEMBLEE MORSE
C ------------------------
         CALL ASSAMA(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFAMAT,NIAMAT,
     +                 NFAMAT,NIAMAT)
         END IF
         IF(IEBE.EQ.0) THEN
C
C APPEL DU MODULE ASEMBV  = > S.D. B (SECONDS MEMBRES ASSEMBLES)
C ----------------------
         NCODSB  = -1
         NIBE     = NIBS
         NTB     = 0
         CALL ASEMBV(M,NOT2,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +                 NFBE,NIBE,NTB)
         CALL TUERSD(M,'TAE ',NITAE,1)
         END IF
C
C APPEL DU MODULE CLIMGC  = > S.D AMAT ET B MODIFIEES PAR CONDITIONS
C ----------------------     AUX LIMITES . D.L BLOQUES
         IF ( IEBDCL .EQ. 1 ) THEN
            NIVO    = 3
            VTG     = 1.
       CALL CLIMGC(M,NIVO,VTG,NFNDL1,NINDL1,NFAMAT,NIAMAT,NFBE,NIBE,
     +                 NFBDCL,NIBDCL,NFAMAT,NIAMAT,NFBE,NIBE)
            END IF
C         END IF
C
C FACTORISATION ET RESOLUTION
C ---------------------------
      NOMTA0 = '////'
      CALL  CONDLU(M,SIGMA,NIVEAU,NFAMAT,NIAMAT,
     S                            NFAMAC,NIAMAC)
      IF (IECOMP.EQ.1) THEN
         CALL CCAMAT(M,RAPORT,NFAMAC,NIAMAC,NFAMAC,NIAMAC)
      END IF
  
      CALL  DGRADA(M,EPS,NOMTA0,NCLRL,
     S                   NFBDCL,NIBDCL,NFNDL1,NINDL1,
     S                   NFAMAT,NIAMAT,NFBE,NIBE,
     S                   NFAMAC,NIAMAC,NFBS,NIBS)
C
C  IMPRESSION DE LA SOLUTION
C  -------------------------
         CALL IMB(M,NFBS,NIBS,IMPRB)
         CLOSE(NFDATA)
         IF(IEAMAT.EQ.0) CLOSE(NFNOPO)
         IF ( IEAMAT.EQ.0. AND. ND .EQ. 0 ) CLOSE(NFNDL1)
         IF ( IEBDCL .EQ. 1 ) CLOSE(NFBDCL)
C         CLOSE(NFTAE)
         IF(IEAMAT.NE.0)  CLOSE(NFAMAT)
         CLOSE(NFAMAC)
         IF(IEBE.NE.0) CLOSE(NFBE)
         CLOSE(NFBS)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
  100 FORMAT(1X,66('*')/' APPEL DE LA RESOLUTION',                      #F
     + ' GRADIENT CONJUGUE AVEC FICHIERS SEQUENTIELS'/1X,66('*')/)      #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  150 FORMAT('  ** ERREUR DGCW : PAS DE RIGIDITE !',/,                  #F
     +       '                     PAS DE COMBINAISON LINEAIRE !',/,    #F
     +       '       VERIFIEZ VOTRE S.D TAE ')                          #F
  160 FORMAT(' -- NUMERO DE LA COMBINAISON LINEAIRE A TRAITER ( < ',I3  #F
     +           ,' )' )                                                #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')        #F
C 
C 100 FORMAT(1X,60('*')/' EXECUTING THE CONJUGATE GRADIENT ',           #GB
C    + /1X,60('*')/)                                                    #GB
C 110 FORMAT(' %% ERROR DGCW: WRONG RESPONSE - TRY AGAIN')              #GB
C 140 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 150 FORMAT('  ** ERROR DGCW : NO STIFFNESS !',/,                      #GB
C    +       '                    NO LINEAR COMBINATION !',/,           #GB
C    +       '     VERIFY YOUR D.S. TAE ')                              #GB
C 160 FORMAT(' -- NUMBER OF THE LINEAR COMBINATION TO PROCESS ( < ',I3  #GB
C    +           ,' )' )                                                #GB
C 300 FORMAT(' -- PRINT PARAMETER FOR THE EXECUTION ? ')                #GB
      END

