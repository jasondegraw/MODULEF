      SUBROUTINE ELAPLW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE PREPAC , ASSMUA , ASEMBV , CLIMPC ,CHOLPC,   ELAP2A
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  G. LE MEUR    LAL-ORSAY  DECEMBRE 84
C
C *********  VERSION MODIFIEE PAR PIERROT CEBTP EN SEPT 88
C *********  AVEC CONSTANTES DE PLASTIFICATION VARIABLES PAR
C *********  SOUS DOMAINES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  NB: ON SUPPOSE QUE LE NOMBRE DE SOUS-DOMAINES NE DEPASSE PAS 30
C      SINON MODIFIER LE DIMENSIONNEMENT DE TENSEL ET LA
C      VALEUR DE NSDMAX(NOMBRE MAX DE SS-DOMAINES)
C  ...................................................................
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20,TYPESD*4
      LOGICAL ITEST,ISORT
C
      DOUBLE PRECISION TENSEL(21,30),DCPLAS(60),OMEGA,RO,LAMBDA
      DOUBLE PRECISION DM(*)
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      DIMENSION M(*)
C
  100 FORMAT(1X,15('*')/' APPEL DE ELAPLA '/1X,15('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE')
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     &       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)
  200 FORMAT(' %% ERREUR ELAPLW : PLUS DE 30 SOUS-DOMAINES'/
     &       '    REVOIR LE DIMENSIONNEMENT DE TENSEL,ET NSDMAX '
     &      ,'DANS ELAPLW')
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')
C
C  REDEFINIR NSDMAX SI BESOIN
      NSDMAX=30
C
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVELA(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE (IMPRIM,300)
         CALL LECTU1(1,IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
C        ------  PREPAC ET ...  ------
         CALL LIBCAR(NOMFIC)
         NFMAIL = 11
         CALL LECTU1(1,NIMAIL)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LECTU3(1,NDSM,NTY,ND)
         NFNDL1 = 0
         NINDL1 = 0
C        IF ( ND .EQ. 0 ) THEN
C           CALL LIBCAR(NOMFIC)
C           NFNDL1 = 33
C           CALL LECTU1(1,NINDL1)
C           CALL TRUNIT (NFNDL1)
C           CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
C        END IF
C        ------  ASSMUA ET ...  ------
         CALL LIBCAR(NOMFIC)
         NFTAE   = 13
         CALL LECTU1(1,NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
         CALL SDLEC2(M,NFTAE,'XTB2',IATAB2,LTAB2,TYPESD,NTABSD,NIVSD)
         NOT1 = M(IATAB2 + 11)
         NOT2 = M(IATAB2 + 14)
         CALL TUER ('XTB2',M)
C        ------ CLIMPC ET ...  ------
         NFBDCL = 0
         NIBDCL = 0
         CALL LECTU1(1,IEBDCL)
         IF ( IEBDCL .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFBDCL  = 16
            CALL LECTU1(1,NIBDCL)
            CALL TRUNIT (NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C        ------  DRCHPC ET ...  ------
C        CALL LIBCAR(NOMFIC)
C        NFB   = 26
C        CALL LECTU1(1,NIB )
C        CALL TRUNIT (NFB)
C        CALL OUVRIS(NFB,NOMFIC,'UNFORMATTED',0)
C
C APPEL DU MODULE PREPAC  = > S.D. MUA INCOMPLETE PAS DE MATRICE A
C ----------------------
         NNOMAX = 0
         NCLRL  = 0
         NCODST = 1
         NFMUAE = 0
         NIMUAE = 0
         NTMUA  = 0
         CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NIMAIL,
     &           NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAE,NIMUAE,NTMUA,LBDP,
     &           LBDPDL,LNDLMU,LLA,LLB)
C
C APPEL DU MODULE ASSMUA  = > S.D. MUA AVEC A MATRICE ASSEMBLEE PROFIL
C ----------------------
         NFMUA   = 0
         NIMUA   = 0
         CALL ASSMUA(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFMUAE,NIMUAE,
     &           NFMUA,NIMUA)
C
C APPEL DU MODULE ASEMBV = > S.D. B (SECONDS MEMBRES ASSEMBLES)
C ----------------------
         NCODSB  = -1
         NFB     = 0
         NIB     = 0
         NTB     = 0
         CALL ASEMBV(M,NOT2,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     &           NFB,NIB,NTB)
C         CALL TUERSD(M,'TAE ',NITAE,1)
C
C APPEL DU MODULE CLIMPC  = > S.D MUA ET B MODIFIEES PAR CONDITIONS
C ---------------------      AUX LIMITES . D.L BLOQUES
         IF ( IEBDCL .EQ. 1 ) THEN
            NIVO    = 0
            VTG     = 1.E30
            CALL CLIMPC(M,NIVO,VTG,NFNDL1,NINDL1,NFMUA,NIMUA,NFB,NIB,
     &              NFBDCL,NIBDCL,NFMUA,NIMUA,NFB,NIB)
         END IF
C
C APPEL DU MODULE CHOLPC  = > S.D. MUA CONTIENT L TELLE QUE A= TL*L
C ----------------------
         EPS     = 1.E-15
         NENTRE  = 0
         CALL CHOLPC(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUA,NIMUA,NFMUA,
     &           NIMUA,NRETOU)
C
         CALL LIBCAR(NOMFIC)
         NFCOOR  = 12
         CALL LECTU1(1,NICOOR)
         CALL TRUNIT (NFCOOR)
         CALL OUVRIS(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0)
C
         CALL LIBCAR(NOMFIC)
         NFTAES  = 14
         CALL LECTU1(1,NITAES)
         CALL LECTU1(1,NTTAES)
         CALL TRUNIT (NFTAES)
         CALL OUVRIS(NFTAES,NOMFIC,'UNFORMATTED',0)
C
         CALL LECTU1(1,NTTB)
         IF (NTTB .EQ .1) THEN
         CALL LIBCAR(NOMFIC)
         NFBS = 27
         CALL LIBENT(NIBS)
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
         END IF
C
C  LECTURE SUR NFDATA DES DONNEES POUR ELAPLA
C
         CALL LECTU1(1,IMPTA)
         CALL LECTU4(1,NDIM,NDSDD,NOTEL,IOPLAS)
         IF( NDSDD.GT.NSDMAX ) THEN
            WRITE (IMPRIM,200)
            STOP
         END IF
C        CALL LIBRDP(DCPLAS(1))
C        CALL LIBRDP(DCPLAS(2))
            IF( IOPLAS . EQ . 1 ) THEN
                DO 5 K = 1 , NDSDD
 5              CALL LIBRDP( DCPLAS( K ) )
            ELSE
                KK = 0
            DO 6 K = 1 , NDSDD
                KK = KK + 1
                CALL LIBRDP ( DCPLAS(KK))
                KK = KK +1
 6              CALL LIBRDP ( DCPLAS(KK))
            ENDIF
         IF ( NOTEL.GT.0 ) THEN
            DO 10  K=1,NDSDD
            CALL LIBRDP(TENSEL(1,K))
            CALL LIBRDP(TENSEL(2,K))
   10       CONTINUE
         ELSE
            IF ( NDIM.EQ.2 ) NDIM2=6
            IF ( NDIM.EQ.3 ) NDIM2=21
            DO 11  K=1,NDSDD
                DO 12  KK=1,NDIM2
                CALL LIBRDP(TENSEL(KK,K))
   12           CONTINUE
   11       CONTINUE
         END IF
         CALL LECTU1(1,NALG)
         IF ( NALG.EQ.4 ) THEN
            CALL LIBRDP(LAMBDA)
         ELSE
            IF ( NALG.EQ.3 ) THEN
               CALL LIBRDP(OMEGA)
               CALL LIBRDP(RO)
            END IF
         END IF
         CALL LECTU1(1,NMAXIT)
C
C
C APPEL DU MODULE ELAPLA = > S.D. TAES CONTIENT LES CONTRAINTES
C
         CALL ELAPLA(M,M,M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFBDCL,NIBDCL,
     &   NFMUA,NIMUA,NFB,NIB,NFNDL1,NINDL1,NFTAES,NITAES,NTTAES,
     &   NFBS,NIBS,NTTB,
     &   NOTEL,IOPLAS,TENSEL,DCPLAS,NALG,OMEGA,RO,LAMBDA,
     &   NMAXIT,NFTAE,NITAE)
C
C  IMPRESSION DE LA SOLUTION
C  -------------------------
C        CALL IMTAE(M,NFTAES,NITAES,IMPTA)
         CLOSE(NFDATA)
         CLOSE(NFMAIL)
         IF ( ND .EQ. 0 ) CLOSE(NFNDL1)
         IF ( IEBDCL .EQ. 1 ) CLOSE(NFBDCL)
         CLOSE(NFTAE)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         STOP
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
      END
