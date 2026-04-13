      SUBROUTINE CHOLPW(M,DM,IACDIR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE PREPAC , ASMAPC , ASMBMC , CLIMPC , CHOLPC , DRCHPC , IMB
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20,NOMFI1,NOMFI2,TYPESD*4
      LOGICAL ITEST,ISORT
      DIMENSION M(*),NZTAE(22)
      DOUBLE PRECISION DM(*)
C
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVCHC(M,NOMFIC,IACDIR)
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
C        ------  ASMAPC ET ...  ------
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
         IF(IACDIR.EQ.0) THEN
C        ------  DRCHPC ET ...  ------
         CALL LIBCAR(NOMFIC)
         NFBS  = 26
         CALL LIBENT(NIBS)
          CALL TRUNIT (NFBS)
          CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C
         ELSE
C
C        ------- DRCHPS ET ... -------
         NFMUA1=-20
         CALL LIBCAR(NOMFI1)
         CALL LIBENT(NIMUA1)
         NFBS=-26
         CALL LIBCAR(NOMFI2)
         CALL LIBENT(NIBS)
         END IF
C        ------  IMB  ------
         CALL LIBENT(IMPRB)
C
C APPEL DU MODULE PREPAC  = > S.D. MUA INCOMPLETE PAS DE MATRICE A
C ----------------------
         NNOMAX = 0
         NCODST = 1
         NFMUAE = 0
         NIMUAE = 0
         NTMUA  = 0
         CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NIMAIL,
     +           NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAE,NIMUAE,NTMUA,LBDP,
     +           LBDPDL,LNDLMU,LLA,LLB)
C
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
C      ------         --------
       IF(IACDIR.EQ .0) THEN
      CALL CHOL1W(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFMUAE,NIMUAE,
     + NOT2,NDSM,NCLRL,NFBDCL,NIBDCL,IEBDCL,NFBS,NIBS)
C
        ELSE
          CALL LIBENT(LPAGE)
        NMUPAG=1.3*(LLA/LPAGE+5)
        NBPAG=1.3*(LLB/LPAGE+4)
        PRINT*, 'LPAGE  = ',LPAGE
        PRINT*, 'NBPAG = ',NBPAG
C
         CALL TRUNIT (NFMUA1)
         NFMUA1 = -NFMUA1
         CALL OUVRIS(-NFMUA1,NOMFI1,'DIRECT',LPAGE*IINFO('RECL'))
         CALL TRUNIT (NFBS)
         NFBS = -NFBS
         CALL OUVRIS(-NFBS,NOMFI2,'DIRECT',LPAGE*IINFO('RECL'))
        CALL INIDIR(2,M)
        CALL DEFDIR(-NFMUA1,NMUPAG,LPAGE,M)
        CALL DEFDIR(-NFBS,NBPAG,LPAGE,M)
C
        CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTY,NFMAIL,NIMAIL,
     +    NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUA1,NIMUA1,NTMUA,LBDP,
     +    LBDPDL,LNDLMU,LLA,LLB)
        CALL CHOL2W(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFMUA1,NIMUAE,
     + NOT2,NDSM,NCLRL,NFBDCL,NIBDCL,IEBDCL,NFBS,NIBS,
     + NOMFI1,NOMFI2,LPAGE)
       END IF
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
        IF(IACDIR.EQ.0) THEN
          CLOSE(NFBS)
        ELSE
          CLOSE(-NFBS)
          CLOSE(-NFMUA1)
        END IF
           CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:3) .EQ. 'END' ) THEN
        RETURN
      ELSE
        WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
C 100 FORMAT(1X,38('*')/' EXECUTING THE CHOLESKY',                      #GB
C    + ' SOLUTION METHOD '/1X,38('*')/)                                 #GB
C 110 FORMAT(' %% ERROR CHOLPW: WRONG RESPONSE - TRY AGAIN')            #GB
C 140 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 150 FORMAT('  ** ERROR CHOLPW : NO STIFFNESS !',/,                    #GB
C    +       '                    NO LINEAR COMBINATION !',/,           #GB
C    +       '     VERIFY YOUR D.S. TAE ')                              #GB
C 160 FORMAT(' -- NUMBER OF THE LINEAR COMBINATION TO PROCESS ( < ',I3  #GB
C    +           ,' )' )                                                #GB
C 300 FORMAT(' -- PRINT PARAMETER FOR THE EXECUTION ? ')                #GB
C
  100 FORMAT(1X,42('*')/' APPEL DE LA RESOLUTION',                      #F
     + ' METHODE DE CHOLESKY '/1X,42('*')/)                             #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  150 FORMAT('  ** ERREUR CHOLPW : PAS DE RIGIDITE !',/,                #F
     +       '                     PAS DE COMBINAISON LINEAIRE !',/,    #F
     +       '       VERIFIEZ VOTRE S.D TAE ')                          #F
  160 FORMAT(' -- NUMERO DE LA COMBINAISON LINEAIRE A TRAITER ( < ',I3  #F
     +           ,' )' )                                                #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')        #F
C
      END
