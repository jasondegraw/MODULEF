      SUBROUTINE ASSGCW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE PREPGC , ASSAMA, ASEMBV  POUR UNE MATRICE DE MASSE ,
C   DE RIGIDITE ET UN SECOND MEMBRE . ET SAUVEGARDE SUR FICHIER .
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F BAY     INRIA 1984 -  D STEER 
C  ...................................................................
      CHARACTER*72 NOMFIC,NOMPRO*20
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
         CALL CNVASG(M,NOMFIC)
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
         CALL LIBENT(IEAMAM)
         IF ( IEAMAM .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NIAMAM)
            CALL LIBENT(NCODSM)
            CALL TRUNIT (NFAMAM)
            CALL OUVRIS(NFAMAM,NOMFIC,'UNFORMATTED',0)
         END IF
         CALL LIBENT(IEAMAK)
         IF ( IEAMAK .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NIAMAK)
            CALL LIBENT(NCODSK)
            CALL TRUNIT (NFAMAK)
            CALL OUVRIS(NFAMAK,NOMFIC,'UNFORMATTED',0)
         END IF
         IF ( IEAMAM .EQ. 1  .OR.  IEAMAK .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NINOPO)
            CALL TRUNIT (NFNOPO)
            CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
C
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NIMAIL)
            CALL TRUNIT (NFMAIL)
            CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
C
            CALL LIBENT(NCLRL)
            IF ( NCLRL .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NIBDCL)
            CALL TRUNIT (NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
            END IF
         END IF
C
         CALL LIBENT(IEF)
         IF ( IEF .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NIBF)
            CALL TRUNIT (NFBF)
            CALL OUVRIS(NFBF,NOMFIC,'UNFORMATTED',0)
         END IF
         CALL LECTU3(1,NDSM,NTY,ND)
         NFNDL1 = 0
         NINDL1 = 0
         IF ( ND .EQ. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C        ------  ASSAMA ET ...  ------
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
         NOT1 = 0
         NOT2 = 0
         IF ( IEAMAK .EQ. 1 ) CALL LIBENT(NOT1)
         IF ( IEF .EQ. 1 ) CALL LIBENT(NOT2)
         NFBDCL = 0
         NIBDCL = 0
C
C APPEL DU MODULE PREPGC  = > S.D. AMAT INCOMPLETE PAS DE MATRICE A
C ----------------------
         NCLRL  = 0
         NTAMAT = 0
         IF ( IEAMAM .EQ. 1 ) THEN
            NIAMAT = NIAMAM
            NOT    = 1
            NFAMAT = NFAMAM
            CALL PREPGC(M,ND,NCODSM,NTY,NCLRL,NFBDCL,NIBDCL,
     +                    NFNDL1,NINDL1,NFNOPO,NINOPO,
     +                    NFAMAT,NIAMAT,NTAMAT,LTAMAT)
C
C APPEL DU MODULE ASSAMA  = > S.D. AMAT AVEC A MATRICE ASSEMBLEE MORSE
C ----------------------
         CALL ASSAMA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFAMAT,NIAMAT,
     +                    NFAMAT,NIAMAT)
         END IF
C
C APPEL DU MODULE PREPGC  = > S.D. AMAT INCOMPLETE PAS DE MATRICE A
C ----------------------
         IF ( IEAMAK .EQ. 1 ) THEN
            NIAMAT = NIAMAK
            NOT    = NOT1
            NFAMAT = NFAMAK
            CALL PREPGC(M,ND,NCODSK,NTY,NCLRL,NFBDCL,NIBDCL,
     +                   NFNDL1,NINDL1,NFNOPO,NINOPO,
     +                   NFAMAT,NIAMAT,NTAMAT,LTAMAT)
C
C APPEL DU MODULE ASSAMA  = > S.D. AMAT AVEC A MATRICE ASSEMBLEE MORSE
C ----------------------
         CALL ASSAMA(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFAMAT,NIAMAT,
     +                    NFAMAT,NIAMAT)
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
         IF ( IEAMAM .EQ. 1 ) CLOSE(NFAMAM)
         IF ( IEAMAK .EQ. 1 ) CLOSE(NFAMAK)
         IF ( IEAMAM .EQ. 1  .OR.  IEAMAK .EQ. 1 ) THEN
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
C
C 100 FORMAT(1X,28('*')/' MORSE ASSEMBLAGE  EXECUTION'/1X,28('*')/)     #GB
C 110 FORMAT(' %% ERROR ASSGCW: WRONG RESPONSE - TRY AGAIN')            #GB
C 140 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 300 FORMAT(' --PRINT PARAMETER FOR EXECUTION ? ')                     #GB
C
  100 FORMAT(1X,28('*')/' APPEL DES ASSEMBLAGES MORSES'/1X,28('*')/)    #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')        #F
C
      END
