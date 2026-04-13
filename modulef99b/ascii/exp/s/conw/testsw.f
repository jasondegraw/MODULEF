      SUBROUTINE TESTSW(M,DM,FFRONT,VALCLR,VALCLD)
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DU TEST : DE COMACO A LA RESOLUTION
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20,NOMBIB*4
      LOGICAL ITEST,ISORT,FONINT
      DOUBLE PRECISION VALCLD
      COMPLEX VALCLC
      EXTERNAL FFRONT,VALCLR,VALCLD,VALCLC
      DIMENSION ICODEL(100),NOSDC(100),NOSC(100),NOLC(100),M(*)
      DIMENSION IOPT(4),NONDSD(100),NOREFD(100),RO(100),GTRANS(100),
     +          CONDUC(100),FOMEGA(100),FGAMMA(100),THEPSI(100)
      DIMENSION NOFR(300),VAL(1000)
      DOUBLE PRECISION DVAL(1000)
      DOUBLE PRECISION DL1(100),DL2(100),DM(*),ERO(100),TENSEL(100),
     +                 EFOMEG(100),EFGAMM(100),EPSZER(100),SIGZER(100)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
C
  100 FORMAT(1X,13('*')/' APPEL DE TEST : ( ENCHAINEMENT COMPLET ) '
     +      /1X,13('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE '/)
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  300 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SD ',A,' ? ')
  310 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ?')
C
      WRITE (IMPRIM,100)
      FONINT = .FALSE.
C
C  APPEL DU MODULE  TEST = >  S.D. B ( SOLUTION )
C  ----------------------------------------------
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
C     ------  CREER LE FICHIER DES DONNEES  ------
         CALL CNVTES(M,NOMFIC)
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
C     ------  CE FICHIER EXISTE DEJA  ------
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         REWIND NFDATA
         WRITE (IMPRIM,300) 'MAIL'
         CALL LIBENT(IMPMAI)
         WRITE (IMPRIM,300) 'COOR'
         CALL LIBENT(IMPCOO)
         WRITE (IMPRIM,300) 'TAE'
         CALL LIBENT(IMPTAE)
         WRITE (IMPRIM,300) 'BDCL'
         CALL LIBENT(IMPBDC)
         WRITE (IMPRIM,310)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C     LECTURE SUR 37 DES DONNEES
C     --------------------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE COMACO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
         CALL LECTU2(1,NDIM,NNR)
         NNRS     = NNR
         IDTECA   = 0
         CALL LIBMAJ(NOMBIB)
         ICODEL(1) = 1
         CALL LIBHOL(ICODEL(2))
         CALL LIBHOL(ICODEL(3))
         CALL LIBENT(ICODEL(4))
         IF ( ICODEL(4) .EQ. 1 ) THEN
            ICODEL(5) = ICODEL(2)
            ICODEL(6) = ICODEL(3)
         END IF
C
         CALL LIBCAR(NOMFIC)
         NFNOPO = 10
         CALL LIBENT(NINOPO)
         CALL TRUNIT (NFNOPO)
         CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         NFMAIL = 11
         CALL LIBENT(NIMAIL)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIS(NFMAIL,NOMFIC,'UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         NFCOOR = 12
         CALL LIBENT(NICOOR)
         CALL TRUNIT (NFCOOR)
         CALL OUVRIS(NFCOOR,NOMFIC,'UNFORMATTED',0)
C
         NDSD   = 1
         NBSDC  = 0
         NBSC   = 0
         NBLC   = 0
         NTMAIL = 0
         NTCOOR = 0
         NDCSMC = 100000
         NOPOEX   = 1
         NOPFI    = 0
         CALL COMACO(M,NDIM,NDSD,NBSDC,NOSDC,NNR,NBSC,NOSC,NBLC,NOLC,
     +      IDTECA,ICHAR4(NOMBIB),ICODEL,NOPOEX,NFNOPO,NINOPO,NFMAIL,
     +      NIMAIL,NTMAIL,NOPFI,NFCOOR,NICOOR,NTCOOR,NPACD,NDCSMC,
     +      FONINT,FFRONT)
         NNR = NNRS
         CALL IMMAIL(M,NFMAIL,NIMAIL,IMPMAI)
         CALL IMCOOR(M,NFCOOR,NICOOR,IMPCOO)
         CLOSE(NFNOPO)
         NTYP = 5
         IF ( NOMBIB .EQ. 'THER' ) NTYP = 2
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE THERCT OU ELASCT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
         CALL LIBCAR(NOMFIC)
         NFTAE  = 13
         NTTAE  = 0
         CALL LECTU1(1,NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'UNFORMATTED',0)
C
         CALL LIBENT(NFPOBA)
         IF ( NFPOBA .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFPOBA = 20
            CALL INIDIR(1,M)
            CALL TRUNIT (NFPOBA)
            CALL OUVRIS(NFPOBA,NOMFIC,'OLD,DIRECT',0)
            NFPOBA = -20
         END IF
         CALL BAVARD(IMPTAE)
C
         CALL LIBENT(NPROV)
         NTHELA = 0
         NFB0   = 0
         NIB0   = 0
         NFNDL1 = 0
         NINDL1 = 0
C
         CALL LIBENT(NTHELA)
         IF ( NTHELA .EQ. 2  .OR.  NTHELA .EQ. 3 ) THEN
            CALL LIBCAR(NOMFIC)
            NFB0  = 26
            CALL LIBENT(NIB0)
            CALL TRUNIT (NFB0)
            CALL OUVRIS(NFB0,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C
        CALL LECTU4(1,IOPT(1),IOPT(2),IOPT(3),IOPT(4))
        NNTAE = ICHAR4(':RIE')
        NL    = 0
C
        CALL LECTU2(1,NAXIS,ISO)
        NDSDD = 1
        NONDSD(1) = 1
        NBREFD = NNR
        DO 3 J=1,NNR
            NOREFD(J) = J
    3   CONTINUE
        NDSM = 1
C
C      LECTURE DES DONNEES DE THERCT
C      -----------------------------
         IF ( NPROV .EQ. 1 ) THEN
            IFLU = 0
            IF ( IOPT(1) .NE. 0 ) THEN
               CALL LIBRSP(RO(1))
            END IF
            NDIM1 = 3
            IF ( NDIM .EQ. 3 ) NDIM1 = 6
            IF ( IOPT(2) .EQ. 0 ) GO TO 123
    4          CONTINUE
               CALL LIBENT(NOPTIO)
               LCOND = NDIM1
               CALL LECTUT(2,CONDUC,LCOND)
               CALL LECTUT(2,GTRANS,NNR)
  123       CONTINUE
            IF ( IFLU .EQ. 1 ) GO TO 5
            IF ( IOPT(3) .NE. 0 ) THEN
               CALL LIBRSP(FOMEGA(1))
               CALL LECTUT(2,FGAMMA,NNR)
            END IF
            IF ( IOPT(2) .EQ. 0  .AND.  IOPT(4) .NE. 0 ) THEN
               IFLU = 1
               GO TO 4
            END IF
    5       CONTINUE
            IF ( NTHELA .EQ. 1 ) THEN
               LEPSI = NDIM1
               IF ( NAXIS .EQ. 1 ) LEPSI = 4
               LTHEP = LEPSI
               CALL LECTUT(2,THEPSI,LTHEP)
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
               CALL LIBRDP(ERO(1))
            END IF
            NDIM2 = 6
            IF ( NDIM .EQ. 3 ) NDIM2 = 21
            IF ( NAXIS .EQ. 1 ) NDIM2 = 10
            IF ( IOPT(2) .EQ. 0 ) GO TO 124
    7          CONTINUE
               CALL LIBENT(NOPTIO)
               LTEN = 2 * NDIM2
               CALL LECTUT(5,TENSEL,LTEN)
  124       CONTINUE
            IF ( IFLU .EQ. 1 ) GO TO 8
            NCOMP = NDIM
            IF ( NAXIS .EQ. 1 ) NCOMP = 2
            IF ( IOPT(3) .NE. 0 ) THEN
               LEFOM = 2 * NCOMP
               LEFGA = 2 * NCOMP * NBREFD
               CALL LECTUT(5,EFOMEG,LEFOM)
               CALL LECTUT(5,EFGAMM,LEFGA)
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
               IF ( NTHELA .LT. 4 ) THEN
                  LEPS = 2 * LEPSI
                  CALL LECTUT(5,EPSZER,LEPS)
               END IF
               IF ( NTHELA .GE. 3 ) THEN
                  LSIG = 2 * LEPSI
                  CALL LECTUT(5,SIGZER,LSIG)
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
         CALL BAVARD(IMPRE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE COBDC1
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
         CALL LIBENT(IEBDCL)
         IF ( IEBDCL .EQ. 1 ) THEN
            IEMAIL = 1
            CALL LIBCAR(NOMFIC)
            NFBDCL  = 16
            CALL LECTU1(1,NIBDCL)
            CALL TRUNIT (NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'UNFORMATTED',0)
            CALL LECTU2(1,ICONST,NBFR)
            DO 9 I=1,NBFR
               J1 = I
               J2 = NBFR + I
               J3 = 2 * NBFR + I
               CALL LECTU2(1,NOFR(J1),NOFR(J2))
               CALL LIBHOL(NOFR(J3))
    9       CONTINUE
C
            NFCOOR = 0
            NICOOR = 0
            IECORN = 0
            IF ( ICONST .EQ. 1 ) THEN
               NBFR2 = 2 * NBFR
               IF ( NTYP .EQ. 2 ) CALL LECTUT(NTYP,VAL,NBFR)
               IF ( NTYP .EQ. 5 ) CALL LECTUT(NTYP,DVAL,NBFR2)
                                 ELSE
               CALL LIBENT(IFONC)
               CALL LIBCAR(NOMFIC)
               NFCOOR  = 12
               CALL LECTU2(1,NICOOR,IECORN)
               CALL TRUNIT (NFCOOR)
               CALL OUVRIS(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0)
               IF ( IECORN .NE. 0 ) THEN
                  CALL LIBCAR(NOMFIC)
                  NFCORN = 50
                  NTCORN = 0
                  CALL LIBENT(NICORN)
            CALL TRUNIT (NFCORN)
            CALL OUVRIS(NFCORN,NOMFIC,'UNFORMATTED',0)
                  CALL CORNOE(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFCORN,
     +                        NICORN,NTCORN)
               END IF
               IF ( ICONST .EQ. 2  .AND.  IFONC .NE. 0 ) THEN
                  CALL LIBENT(LCOU)
                  CALL FONINI(M,500+100*LCOU,ICODE)
                  IACOU = 0
                  NCOU  = ICHAR4(':COU')
                  CALL READRE(1,':COU',IACOU,LCOU,M,IRET)
                  CALL FONDEN(M,M(IACOU),LCOU,ICODE)
                  FONINT = .TRUE.
                  IF ( ICODE .NE. 0 ) STOP
               END IF
            END IF
C
            IETYNO = 0
            NFTYNO = 0
            NITYNO = 0
            IEMPLR = 0
            NFMPLR = 0
            NIMPLR = 0
            NOPFI = 0
C
C      APPEL DE COBDC1
C      ---------------
            IF ( IECORN .EQ. 0 ) THEN
               NFCORR = NFCOOR
               NICORR = NICOOR
                                 ELSE
               NFCORR = NFCORN
               NICORR = NICORN
            END IF
            NTBDCL = 0
            NCLRL = 0 
            ITA56 = 0
            NMTRL = 0
            IF ( NTYP .EQ. 2 ) THEN
        CALL COBDC1(M,ICONST,NBFR,NOFR,NTYP,VAL,NCLRL,NMTRL,ITA56,ITA56,
     +          IEMAIL,NFMAIL,NIMAIL,
     +          IETYNO,NFTYNO,NITYNO,IEMPLR,NFMPLR,NIMPLR,
     +          NFNDL1,NINDL1,NFCORR,NICORR,NFBDCL,NIBDCL,NTBDCL,NOPFI,
     +          FONINT,VALCLR,VALCLD,VALCLC)
            ELSE IF ( NTYP .EQ. 5 ) THEN
       CALL COBDC1(M,ICONST,NBFR,NOFR,NTYP,DVAL,NCLRL,NMTRL,ITA56,ITA56,
     +          IEMAIL,NFMAIL,NIMAIL,
     +          IETYNO,NFTYNO,NITYNO,IEMPLR,NFMPLR,NIMPLR,
     +          NFNDL1,NINDL1,NFCORR,NICORR,NFBDCL,NIBDCL,NTBDCL,NOPFI,
     +          FONINT,VALCLR,VALCLD,VALCLC)
            END IF
            CALL IMBDCL(M,NFBDCL,NIBDCL,IMPBDC)
            IF ( ICONST .EQ. 2 ) CLOSE(NFCOOR)
            IF ( IECORN .NE. 0 ) CLOSE(NFCORN)
      ELSE
         NFBDCL = 0
         NIBDCL = 0
      END IF
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE PREPAC , ASSMUA , ASEMBV , CLIMPC , CHOLPC , DRCHPC , IMB
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
         CALL LECTU2(1,NOT1,NOT2)
         CALL LIBENT(ND)
         CALL LIBCAR(NOMFIC)
         NFBS  = 26
         CALL LIBENT(NIBS)
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
         CALL LIBENT(IMPRB)
C
C APPEL DU MODULE PREPAC  = > S.D. MUA INCOMPLETE PAS DE MATRICE A
C ----------------------
         NNOMAX = 0
         NCLRL  = 0
         NCODST = 1
         NFMUAE = 0
         NIMUAE = 0
         NTMUA  = 0
         CALL PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODST,NTYP,NFMAIL,NIMAIL,
     +           NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUAE,NIMUAE,NTMUA,LBDP,
     +           LBDPDL,LNDLMU,LLA,LLB)
C
C APPEL DU MODULE ASSMUA  = > S.D. MUA AVEC A MATRICE ASSEMBLEE PROFIL
C ----------------------
         NFMUA   = 0
         NIMUA   = 0
         CALL ASSMUA(M,NOT1,NFTAE,NITAE,NFNDL1,NINDL1,NFMUAE,NIMUAE,
     +           NFMUA,NIMUA)
C
C APPEL DU MODULE ASEMBV  = > S.D. B (SECONDS MEMBRES ASSEMBLES)
C ----------------------
         NCODSB  = -1
         NFB     = 0
         NIB     = NIBS
         NTB     = 0
         CALL ASEMBV(M,NOT2,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +           NFB,NIB,NTB)
         CALL TUERSD(M,'TAE ',NITAE,1)
C
C APPEL DU MODULE CLIMPC  = > S.D MUA ET B MODIFIEES PAR CONDITIONS
C ---------------------      AUX LIMITES . D.L BLOQUES
         IF ( IEBDCL .EQ. 1 ) THEN
            NIVO    = 3
            VTG     = 1.
            CALL CLIMPC(M,NIVO,VTG,NFNDL1,NINDL1,NFMUA,NIMUA,NFB,NIB,
     +           NFBDCL,NIBDCL,NFMUA,NIMUA,NFB,NIB)
         END IF
C
C APPEL DU MODULE CHOLPC  = > S.D. MUA CONTIENT L TELLE QUE A= TL*L
C ----------------------
         EPS     = 1.E-15
         NENTRE  = 0
         CALL CHOLPC(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUA,NIMUA,NFMUA,
     +           NIMUA,NRETOU)
C
C APPEL DU MODULE DRCHPC  = > S.D B CONTIENT LES DEPLACEMENTS
C ----------------------
         NIVEAU  = 3
         CALL DRCHPC(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFMUA,NIMUA,NFB,NIB,
     +           NFBDCL,NIBDCL,NFBS,NIBS)
C
C  IMPRESSION DE LA SOLUTION
C  -------------------------
         CALL IMB(M,NFBS,NIBS,IMPRB)
         CLOSE(NFMAIL)
         CLOSE(NFTAE)
         CLOSE(NFBS)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
      END
