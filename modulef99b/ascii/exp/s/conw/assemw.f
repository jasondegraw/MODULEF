      SUBROUTINE ASSEMW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE PREPAC , ASSMUA  POUR UNE MATRICE DE MASSE , DE RIGIDITE
C  ET UN SECOND MEMBRE . ET SAUVEGARDE SUR FICHIER .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20,TYPESD*4
      LOGICAL ITEST,ISORT
      DIMENSION M(*),NZTAE(22)
      DOUBLE PRECISION VAL,DM(*)
C
  100 FORMAT(1X,49('*')/' APPEL DES ASSEMBLAGES PROFILS'/1X,49('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE')
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)
  150 FORMAT('  ** ERREUR ASSEMW : PAS DE RIGIDITE !',/,
     +       '                     PAS DE COMBINAISON LINEAIRE !',/,
     +       '       VERIFIEZ VOTRE S.D TAE ')
  160 FORMAT(' -- NUMERO DE LA COMBINAISON LINEAIRE A TRAITER ( < ',I3
     +           ,' )' )
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')
C
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVASS(M,NOMFIC)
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
         CALL LIBENT(IEMUAM)
         IF ( IEMUAM .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFMUAM = 17
            CALL LIBENT(NIMUAM)
            CALL LIBENT(NCODSM)
            CALL TRUNIT (NFMUAM)
            CALL OUVRIS(NFMUAM,NOMFIC,'UNFORMATTED',0)
         END IF
         CALL LIBENT(IEMUAK)
         IF ( IEMUAK .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFMUAK = 18
            CALL LIBENT(NIMUAK)
            CALL LIBENT(NCODST)
            CALL TRUNIT (NFMUAK)
            CALL OUVRIS(NFMUAK,NOMFIC,'UNFORMATTED',0)
         END IF
         IF ( IEMUAM .EQ. 1  .OR.  IEMUAK .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFMAIL = 11
            CALL LIBENT(NIMAIL)
            CALL TRUNIT (NFMAIL)
            CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
C
            CALL LIBENT(NCLRL)
            IF ( NCLRL .NE. 0 ) THEN
              CALL LIBCAR(NOMFIC)
              CALL LIBENT(NIBDCL)
              NFBDCL = 16
              CALL TRUNIT (NFBDCL)
              CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
            ELSE
              NIBDCL = 0
              NFBDCL = 0
            END IF
         END IF
C
         CALL LIBENT(IEF)
         IF ( IEF .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFBF = 27
            CALL LIBENT(NIBF)
            CALL TRUNIT (NFBF)
            CALL OUVRIS(NFBF,NOMFIC,'UNFORMATTED',0)
         END IF
         CALL LECTU3(1,NDSM,NTY,ND)
         NFNDL1 = 0
         NINDL1 = 0
         IF ( ND .EQ. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFNDL1 = 33
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
            CALL INTNDL
         END IF
C        ------  ASSMUA ET ...  ------
         CALL LIBCAR(NOMFIC)
         NFTAE   = 13
         CALL LIBENT(NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
         CALL SDLEC2(M,NFTAE,'XTB2',IATAB2,LTAB2,TYPESD,NTABSD,NIVSD)
C
         NOT1    = M(IATAB2 + 11)
         IF (NOT1 .EQ.0 .AND. IEMUAK .EQ. 1) THEN
           NOCOMB = M(IATAB2+12)
           IF (NOCOMB .EQ. 0) THEN
             WRITE(IMPRIM,150)
             CALL ARRET(150)
           ENDIF
           IF (M(IATAB2+13) .EQ. 1) THEN
             NOT1 = 1
           ELSE
   10        WRITE(IMPRIM,160) M(IATAB2+13)+1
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
C APPEL DU MODULE PREPAC  = > S.D. MUA INCOMPLETE PAS DE MATRICE A
C ----------------------
         NNOMAX = 0
         NFMUAE = 0
         NTMUA  = 0
         IF ( IEMUAM .EQ. 1 ) THEN
            NIMUAE = NIMUAM
            NOT    = 1
            NFMUA  = NFMUAM
            NIMUA  = NIMUAM
            CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODSM,NTY,NFMAIL,NIMAIL,
     +           NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAE,NIMUAE,NTMUA,LBDP,
     +           LBDPDL,LNDLMU,LLA,LLB)
C
C APPEL DU MODULE ASSMUA  = > S.D. MUA AVEC A MATRICE ASSEMBLEE PROFIL
C ----------------------
            CALL ASSMUA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUAE,NIMUAE,
     +                  NFMUA,NIMUA)
         END IF
C
         IF ( IEMUAK .EQ. 1 ) THEN
            NIMUAE = NIMUAK
            NOT    = NOT1
            NFMUA  = NFMUAK
            NIMUA  = NIMUAK
            CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NIMAIL,
     +           NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAE,NIMUAE,NTMUA,LBDP,
     +           LBDPDL,LNDLMU,LLA,LLB)
C
C APPEL DU MODULE ASSMUA  = > S.D. MUA AVEC A MATRICE ASSEMBLEE PROFIL
C ----------------------
            CALL ASSMUA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFMUAE,NIMUAE,
     +                  NFMUA,NIMUA)
         END IF
C
C APPEL DU MODULE ASEMBV  = > S.D. B (SECONDS MEMBRES ASSEMBLES)
C ----------------------
         IF ( IEF .EQ. 1 ) THEN
           NCODSB  = -1
            NTB     = 0
            CALL ASEMBV(M,NOT2,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +                  NFBF,NIBF,NTB)
         END IF
         CALL TUERSD(M,'TAE ',NITAE,1)
         CLOSE(NFDATA)
         IF ( IEMUAM .EQ. 1 ) CLOSE(NFMUAM)
         IF ( IEMUAK .EQ. 1 ) CLOSE(NFMUAK)
         IF ( IEMUAM .EQ. 1  .OR.  IEMUAK .EQ. 1 ) THEN
            CLOSE(NFMAIL)
            IF ( NCLRL .NE. 0 ) CLOSE(NFBDCL)
         END IF
         IF ( ND .EQ. 0 ) CLOSE(NFNDL1)
         CLOSE(NFTAE)
         IF ( IEF .EQ. 1 ) CLOSE(NFBF)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
      END
