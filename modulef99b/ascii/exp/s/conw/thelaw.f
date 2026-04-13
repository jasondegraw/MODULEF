      SUBROUTINE THELAW(M,DM)
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE THELAS (NEW)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER ( LPAGE = 256 )
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      CHARACTER*72 NOMFIC,NOMSD*4,NOMPRO*20,NOMCOU*4
      DIMENSION IOPT(4),M(*)
      DOUBLE PRECISION D1(100),D2(100),DM(*)
C  SUIVANT VOTRE CHOIX, MODIFIEZ L'APPEL DE THELAS (CALL THENEW)
C__________THERMIQUE
      EXTERNAL TNMASS,TNRAID,TNSECM,TNCNTR
C__________ELASTICITE (TOUS LES ELEMENTS)
      EXTERNAL ENMASS,ENRAID,ENSECM,ENCNTR
C__________ELASTICITE (ELEMENTS 2D)
C      EXTERNAL E2MASS,E2RAID,E2SECM,E2CNTR
C__________ELASTICITE (ELEMENTS 3D)
C     EXTERNAL E3MASS,E3RAID,E3SECM,E3CNTR
C__________ELASTICITE (ELEMENTS POUTRE BARRE)
C      EXTERNAL EPMASS,EPRAID,EPSECM,EPCNTR
C__________ELASTICITE (ELEMENTS AXISYMETRIQUES)
C      EXTERNAL EAMASS,EARAID,EASECM,EACNTR
C__________CALCUL DES DONNEES PHYSIQUES DU PROBLEME
      EXTERNAL FORCEV,MILIEV
C
C
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVTHE(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
         WRITE (IMPRIM,125)
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         REWIND NFDATA
         WRITE (IMPRIM,300)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU (NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         NOMSD = 'MAIL'
         CALL LIBCAR(NOMFIC)
         NFMAIL = 11
         CALL LIBENT(NIMAIL)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
C
         NOMSD = 'COOR'
         CALL LIBCAR(NOMFIC)
         NFCOOR = 12
         CALL LIBENT(NICOOR)
         CALL TRUNIT (NFCOOR)
         CALL OUVRIS(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0)
C
         CALL LIBCAR(NOMFIC)
         NFTAE  = 13
         CALL LECTU2(1,NITAE,NTTAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'UNFORMATTED',0)
C       POBA ?  ------
         CALL LIBENT(NFPOBA)
         IF ( NFPOBA .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFPOBA = 20
            CALL TRUNIT (NFPOBA)
            CALL OUVRIS(NFPOBA,NOMFIC,'DIRECT,OLD',LPAGE*IINFO('RECL'))
            NFPOBA = -NFPOBA
         END IF
C
         NOMSD  = 'MILI'
         CALL LIBENT(IEMILI)
         IF ( IEMILI .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFMILI = 14
            CALL LIBENT(NIMILI)
            CALL TRUNIT (NFMILI)
            CALL OUVRIS(NFMILI,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C
         NOMSD  = 'FORC'
         CALL LIBENT(IEFORC)
         IF ( IEFORC .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFFORC = 15
            CALL LIBENT(NIFORC)
            CALL TRUNIT (NFFORC)
            CALL OUVRIS(NFFORC,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C       NPROV ?  ------
         CALL LIBENT(NPROV)
         NTHELA = 0
         NFB0   = 0
         NIB0   = 0
         NFNDL1 = 0
         NINDL1 = 0
C
C       TRAITEMENT PARTICULIER
C       ----------------------
         IF ( NPROV .EQ. 2  .OR. NPROV .EQ. 4) THEN
            CALL LIBENT(NTHELA)
            IF ( NTHELA .EQ. 2  .OR.  NTHELA .EQ. 3 ) THEN
C
               NOMSD = 'B   '
               CALL LIBCAR(NOMFIC)
               CALL LIBENT(NIB0)
               CALL TRUNIT (NFB0)
               CALL OUVRIS(NFB0,NOMFIC,'OLD,UNFORMATTED',0)
               CALL LIBENT(ND)
               IF ( ND .NE. 0 ) THEN
C                                  NDL1 ------
                  NOMSD = 'NDL1'
                  CALL LIBCAR(NOMFIC)
                  CALL LIBENT(NINDL1)
                  CALL TRUNIT (NFNDL1)
                  CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
                  NNPSEG = 100000
               END IF
            END IF
         ELSE IF (NPROV .EQ. 3) THEN
           CALL LIGCOU(M)
C          RETOUR A UN CONTEXTE THERMIQUE
           NPROV = 1
         END IF
C       IOPT ?  ------
         CALL LECTU4(1,IOPT(1),IOPT(2),IOPT(3),IOPT(4))
C       COMBINAISONS LINEAIRES ?  ------
         CALL LIBHOL(NNTAE)
         CALL LIBENT(NL)
         IF ( NL .NE. 0 ) THEN
            DO 4 J=1,NL
               CALL LIBRDP(D1(J))
               CALL LIBRDP(D2(J))
    4       CONTINUE
         END IF
        CALL LIBMAJ(NOMCOU)
        CALL LIBENT(LVECT)
C
C       APPEL DE THELAS
C       ---------------
C       SI VOUS NE FAITES PAS DE THERMIQUE REMPLACEZ CALL THENEW PAR 
C       UNE SORTIE EN ERREUR  (CALL ARRET(2))
        IF ( NPROV .EQ. 1 ) CALL THENEW(
     +               M,M,M,NFMAIL,NIMAIL,NFCOOR,NICOOR,IEMILI,
     +               NFMILI,NIMILI,IEFORC,NFFORC,NIFORC,NFTAE,
     +               NITAE,NTTAE,IOPT,NL,D1,D2,NNTAE,NPROV,NFPOBA,
     +               NTHELA,NFB0,NIB0,NFNDL1,NINDL1,LVECT,NOMCOU,
     +               TNMASS,TNRAID,TNSECM,TNCNTR,FORCEV,MILIEV)
C
C       SI VOUS NE FAITES PAS D'ELASTICITE REMPLACEZ CALL THENEW PAR 
C       UNE SORTIE EN ERREUR  (CALL ARRET(2))
        IF ( NPROV .EQ. 2  .OR. NPROV.EQ.4 ) CALL THENEW(
     +               M,M,M,NFMAIL,NIMAIL,NFCOOR,NICOOR,IEMILI,
     +               NFMILI,NIMILI,IEFORC,NFFORC,NIFORC,NFTAE,
     +               NITAE,NTTAE,IOPT,NL,D1,D2,NNTAE,NPROV,NFPOBA,
     +               NTHELA,NFB0,NIB0,NFNDL1,NINDL1,LVECT,NOMCOU,
     +               ENMASS,ENRAID,ENSECM,ENCNTR,FORCEV,MILIEV)

         IF ( NPROV .NE. 2 .AND. NPROV .NE. 1 .AND. NPROV .NE. 4) 
     +         CALL ARRET (2) 
C
         CLOSE(NFDATA)
         CLOSE(NFMAIL)
         CLOSE(NFCOOR)
         IF ( IEMILI .NE. 0 ) CLOSE(NFMILI)
         IF ( IEFORC .NE. 0 ) CLOSE(NFFORC)
         CLOSE(NFTAE)
         IF ( NFB0 .NE. 0 ) CLOSE(NFB0)
         IF ( NFPOBA .NE. 0 ) CLOSE(ABS(NFPOBA))
         IF ( NFNDL1 .NE. 0 ) CLOSE(NFNDL1)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
  100 FORMAT(1X,15('*')/' APPEL DE THELAS (NEW): (CALCULS ELEMENTAIRES)'#F
     +      /1X,15('*')/)                                               #F
  110 FORMAT(' %% ERROR THELAW : REPONSE INCORRECTE')                   #F
  125 FORMAT(' !! VOUS UTILISEZ LA NOUVELLE VERSION DE THELAS',/,       #F
     +       ' VOTRE FICHIER DE DONNEES DOIT SE TERMINER PAR :',/,      #F
     +       ' VIDE        1                         $ NOMCOU LVECT')   #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES  ? ')            #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SD ?')                  #F
C
C 100 FORMAT(1X,15('*')/' EXECUTING THELAS (NEW): ( ELEMENT',           #GB
C    +       ' COMPUTATIONS '/1X,15('*')/)                              #GB
C 110 FORMAT(' %% ERROR THELAW: WRONG RESPONSE - TRY AGAIN')            #GB
C 125 FORMAT(' !! YOU USE THE LAST VERSION OF THELAS ',/,               #GB
C    +       ' YOUR DATA FILE MUST END WITH :',/,                       #GB
C    +       ' VIDE        1                         $ NOMCOU LVECT')   #GB
C 140 FORMAT(' -- NAME OF THE DATA FILE  ? ')                           #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +    'EXISTING)  =-=  (F)END  =-=  ?'/4X,'-',22X,'-',36X,'---',/)  #GB
C 300 FORMAT(' -- PRINT PARAMETER ?')                                   #GB
C
      END
