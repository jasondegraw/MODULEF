      SUBROUTINE THELCW(M,DM)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE THERCT OU ELASCT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      CHARACTER*72 NOMFIC,NOMSD*4,OUINON*4,NOMPRO*20
      LOGICAL ITEST,ISORT,ITEST1
      DIMENSION IOPT(4),NONDSD(100),NOREFD(100),RO(100),GTRANS(100),
     +          CONDUC(100),FOMEGA(100),FGAMMA(100),THEPSI(100),M(*)
      DOUBLE PRECISION DL1(100),DL2(100),DM(*),ERO(100),TENSEL(100),
     +                 EFOMEG(100),EFGAMM(100),EPSZER(100),SIGZER(100)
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
         CALL CNVTCT(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END') THEN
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
         CALL LECTEU(NFDATA)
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
            CALL OUVRIS(NFPOBA,NOMFIC,'OLD,DIRECT',256*IINFO('RECL'))
            NFPOBA = -NFPOBA
         END IF
C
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
         CALL LIBENT(NTHELA)
         IF ( NTHELA .EQ. 2  .OR.  NTHELA .EQ. 3 ) THEN
C
            NOMSD = 'B   '
            CALL LIBCAR(NOMFIC)
            NFB0  = 26
            CALL LIBENT(NIB0)
            CALL TRUNIT (NFB0)
            CALL OUVRIS(NFB0,NOMFIC,'OLD,UNFORMATTED',0)
            CALL LIBENT(ND)
            IF ( ND .NE. 0 ) THEN
C                                  NDL1 ------
               NOMSD = 'NDL1'
               CALL LIBCAR(NOMFIC)
               NFNDL1  = 36
               CALL LIBENT(NINDL1)
               CALL TRUNIT (NFNDL1)
               CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
               NNPSEG = 100000
            END IF
         END IF
C       IOPT ?  ------
         CALL LECTU4(1,IOPT(1),IOPT(2),IOPT(3),IOPT(4))
C       COMBINAISONS LINEAIRES ?  ------
         CALL LIBHOL(NNTAE)
         CALL LIBENT(NL)
         IF ( NL .NE. 0 ) THEN
            DO 4 J=1,NL
               CALL LIBRDP(DL1(J))
               CALL LIBRDP(DL2(J))
    4       CONTINUE
         END IF
C      LES SD OU LES REFERENCES A DECRIRE  ------
         CALL LIBENT(NDSDD)
         CALL LECTUT(1,NONDSD,NDSDD)
         CALL LIBENT(NBREFD)
         CALL LECTUT(1,NOREFD,NBREFD)
C
         CALL LECTU3(1,NDIM,NAXIS,ISO)
C
C      LECTURE DES DONNEES DE THERCT
C      -----------------------------
         IF ( NPROV .EQ. 1 ) THEN
            IFLU = 0
            IF ( IOPT(1) .NE. 0 ) THEN
               IF ( NDSDD .NE. 0 ) CALL LECTUT(2,RO,NDSDD)
            END IF
            NDIM1 = 3
            IF ( NDIM .EQ. 3 ) NDIM1 = 6
            IF ( IOPT(2) .EQ. 0 ) GO TO 123
    5          CONTINUE
               CALL LIBENT(NOPTIO)
               LCOND = NDIM1 * NDSDD
               IF ( NDSDD .NE. 0 ) CALL LECTUT(2,CONDUC,LCOND)
               IF ( NBREFD .NE. 0 ) CALL LECTUT(2,GTRANS,NBREFD)
  123       CONTINUE
            IF ( IFLU .EQ. 1 ) GO TO 6
            IF ( IOPT(3) .NE. 0 ) THEN
               CALL LIBENT(NDSM)
               LFOME = NDSM * NDSDD
               LFGAM = NDSM * NBREFD
               IF (NDSDD .NE. 0 ) CALL LECTUT(2,FOMEGA,LFOME)
               IF (NBREFD .NE. 0 ) CALL LECTUT(2,FGAMMA,LFGAM)
            END IF
            IF ( IOPT(2) .EQ. 0  .AND.  IOPT(4) .NE. 0 ) THEN
               IFLU = 1
               GO TO 5
            END IF
    6       CONTINUE
            IF ( NTHELA .EQ. 1 ) THEN
               LEPSI = NDIM1
               IF ( NAXIS .EQ. 1 ) LEPSI = 4
               LTHEP = LEPSI * NDSDD
               IF ( NDSDD .NE. 0 ) CALL LECTUT(2,THEPSI,LTHEP)
            END IF
C
C       APPEL DE THERCT
C       ---------------
            CALL THERCT(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NDSDD,NONDSD,
     +                  NBREFD,NOREFD,NAXIS,NOPTIO,RO,CONDUC,FOMEGA,
     +                  GTRANS,FGAMMA,THEPSI,NDSM,NFTAE,NITAE,NTTAE,
     +                  IOPT,NL,DL1,DL2,NNTAE,NFPOBA,NTHELA,NFB0,NIB0,
     +                  NFNDL1,NINDL1)
         END IF
C
C      LECTURE DES DONNEES DE ELASCT
C      -----------------------------
         IF ( NPROV .EQ. 2 ) THEN
            IFLU = 0
            IF ( IOPT(1) .NE. 0 ) THEN
               IF ( NDSDD .NE. 0 ) CALL LECTUT(5,ERO,2*NDSDD)
            END IF
            NDIM2 = 6
            IF ( NDIM .EQ. 3 ) NDIM2 = 21
            IF ( NAXIS .EQ. 1 ) NDIM2 = 10
            IF ( IOPT(2) .EQ. 0 ) GO TO 124
    7          CONTINUE
               CALL LIBENT(NOPTIO)
               LTEN = 2 * NDIM2 * NDSDD
               IF ( NDSDD .NE. 0 ) CALL LECTUT(5,TENSEL,LTEN)
  124       CONTINUE
            IF ( IFLU .EQ. 1 ) GO TO 8
            NCOMP = NDIM
            IF ( NAXIS .EQ. 1 ) NCOMP = 2
            IF ( IOPT(3) .NE. 0 ) THEN
               CALL LIBENT(NDSM)
               LEFOM = 2 * NCOMP * NDSM * NDSDD
               LEFGA = 2 * NCOMP * NDSM * NBREFD
               IF ( NDSDD .NE. 0 ) CALL LECTUT(5,EFOMEG,LEFOM)
               IF ( NBREFD .NE. 0 ) CALL LECTUT(5,EFGAMM,LEFGA)
            END IF
            IF ( IOPT(2) .EQ. 0  .AND.  IOPT(4) .NE. 0 ) THEN
               IFLU = 1
               GO TO 7
            END IF
    8       CONTINUE
            IF ( NTHELA .GE. 2 ) THEN
               NDIM1 = 3
               IF ( NDIM .EQ. 3 ) NDIM1 = 6
               LEPSI = NDIM1
               IF ( NAXIS .EQ. 1 )  LEPSI = 4
               IF ( NDSDD .NE. 0 ) THEN
                  IF ( NTHELA .LT. 4 ) THEN
                     LEPS = 2 * NDSDD * LEPSI
                     CALL LECTUT(5,EPSZER,LEPS)
                  END IF
                  IF ( NTHELA .GE. 3 ) THEN
                     LSIG = 2 * NDSDD * LEPSI
                     CALL LECTUT(5,SIGZER,LSIG)
                  END IF
               END IF
            END IF
C
C      APPEL DE ELASCT
C      ---------------
            CALL ELASCT(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NDSDD,NONDSD,
     +                  NBREFD,NOREFD,NAXIS,NOPTIO,ERO,TENSEL,EFOMEG,
     +                  EFGAMM,EPSZER,SIGZER,NDSM,NFTAE,NITAE,NTTAE,
     +                  IOPT,NL,DL1,DL2,NNTAE,NFPOBA,NTHELA,NFB0,NIB0,
     +                  NFNDL1,NINDL1)
         END IF
         CLOSE(NFDATA)
         CLOSE(NFMAIL)
         CLOSE(NFCOOR)
         CLOSE(NFTAE)
         IF ( NFPOBA .NE. 0 ) CLOSE(ABS(NFPOBA))
         IF ( NFB0 .NE. 0 ) CLOSE(NFB0)
         IF ( NFNDL1 .NE. 0 ) CLOSE(NFNDL1)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:3) .EQ. 'END' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
C 100 FORMAT(1X,26('*')/' EXECUTING THERCT OR ELASCT : ( ELEMENT ',     #GB
C    +      'COMPUTATIONS )'/1X,26('*')/)                               #GB
C 110 FORMAT(' %% ERROR THELCW: WRONG RESPONSE - TRY AGAIN')            #GB
C 140 FORMAT(' -- NAME OF DATA FILE  ? ')                               #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 300 FORMAT(4X,'-- PRINT PARAMETER FOR THE D.S. ?')                    #GB
C
  100 FORMAT(1X,25('*')/' APPEL DE THERCT OU ELASCT : ( CALCULS ',      #F
     +      'ELEMENTAIRES )'/1X,25('*')/)                               #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES  ? ')            #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  300 FORMAT(4X,'-- PARAMETRE D''IMPRESSION DE LA SD ?')                #F
C
      END
