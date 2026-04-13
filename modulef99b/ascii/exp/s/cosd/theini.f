      SUBROUTINE THEINI(M,NFMAIL,NIVMAI,NZMAIL,NZCOOR,IEMILI,NZMILI,
     +                  IEFORC,NZFORC,NDSM,NFTAE,NIVTAE,NZTAE,NTTAE,
     +                  IOPT,NL,L1,L2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NZB,NFNDL1,NINDL1,LVECT,NC,
     +                  NCOUL,ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU,
     +                   ENERGY,LOI,THENE1,LXBNL,DIRECT,LDIREC,
     +                  NOMCOU,IACOU,IANAR,MMFR,IATRAV,LTRAV,IALOPT,
     +                  LLOPT,IAX,IAITA,IALCPT,IADUDT,IAETRE,IALOTA,
     +                  IAXNOD,LXNOD) 
      INTEGER  DIRECT
      DIMENSION M(*),MFR(4),IOPT(*),loi(0:*),
     +        NZMAIL(67),NZTAE(22),NZMILI(34),NZFORC(34),NZCOOR(16)
     +        ,NZB(16),LIAXEN(2),DIRECT(LDIREC) 
      DOUBLE PRECISION L1(NL),L2(NL) 
      CHARACTER*4 NOMCOU,numalp*1
      COMMON/PAQUET/IPAQUE
      COMMON/ELFINI/NELFI(256)
      EXTERNAL ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU,
     +         ENERGY,THENE1
      DATA NAXENO,LIAXEN /2,200035,200052/
C
  200 FORMAT('     NE :',I5,'    NOE :',I5,'   NTACE :',I5,
     +       ' NNOMAX :',I5,'     ND :',I5,'  NDLMAX :',I5,/,
     +       ' NTYELM :',I5,'  LNOET :',I5,'   NPROV :',I5,
     +       '   NOPT :',I5,' NTHELA :',I5)
  300 FORMAT(8('  ETRE(',I1,') = ',I2))
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      IPAQUE = 0 
C
C  ADRESSES DANS MAIL
C  ------------------ 
      IAMAI2 = NZMAIL(9)
      IAMAI3 = NZMAIL(12)
      IAMAIB = NZMAIL(36)
      IAMAIC = NZMAIL(39)
      IAMAIE = NZMAIL(45)
      IAPTAA = NZMAIL(57)
      IATYEL = NZMAIL(60)
      IAELEM = NZMAIL(66)
      NE     = M(IAMAI3)
      NDIM   = M(IAMAI2)
      NCACAR = M(IAMAI2+6)
      NOPFI  = M(IAMAI2+11)
      NCOPNP = M(IAMAI2+7)
      NBNPO  = 0
      NTYELM = M(IAMAI2+2)
      DO 1 I=1,NTYELM
    1      NBNPO = MAX0(NBNPO,M(IAMAIE+I-1))
C
C  ADRESSES DANS COOR
C  ------------------ 
      IACOO2 = NZCOOR(9)
      IACOO4 = NZCOOR(15)
C
C  ADRESSES DANS FORC
C  ------------------ 
      IF(IEFORC .NE. 0) THEN
         IAFORC = NZFORC(9)
      END IF
C
C  CALCUL DU NOMBRE DE TABLEAUX ASSOCIES
C  -------------------------------------
      NTA  = 0
      IF(IOPT(3) .NE. 0) NTA = 1
      IF(IOPT(4) .NE. 0) NTA = NTA + 1
      IF( NL .EQ. 0 ) THEN
          IF(IOPT(1) .NE. 0) NTA = NTA + 1
          IF(IOPT(2) .NE. 0) NTA = NTA + 1
      ELSE
        NTA = NTA + NL
      END IF
      NTACE = NTA
C
C INITIALISATION DU COMMON ELFINI PAR 1 ER ENREGISTREMENT DE NFPOBA
C -----------------------------------------------------------------
C                 ACCES EN LECTURE UNIQUEMENT
C
      IPROT = 1
      IF(NFPOBA .LT. 0) THEN
         CALL OUVDIR(-NFPOBA,NBPPOB,LPAGPO,IPLEPO,IPROT,M)
         CALL LECDIR(-NFPOBA,1,NELFI)
      END IF

C
C   INITIALISER LES AXES LOCAUX
C   ---------------------------
      IF (NPROV .EQ. 2 .OR. NPROV.EQ.4) THEN
         DO 2 K=1,NAXENO
         DO 2 J=1,NTYELM
            IF(LIAXEN(K) .EQ. M(IAMAIB+4*J-1)) THEN
               CALL TRAXND(M,NXNOD,NTYNOD,IAXNOD,LXNOD)
               GO TO 3
            END IF
    2    CONTINUE
      END IF
C
    3 IF(IEMILI .NE. 0) THEN
C
C        CALCUL DE L'OPTION (ISO,ANISO....)
C
         IAMILI = NZMILI(9)
         NDSD = M(IAMAI3+3)
         IF (NDIM .EQ. 3) THEN
            IAMI = NZMILI(12)
         ELSE
            IAMI = NZMILI(15)
         END IF
         IO = 1000
         DO 10 NDS = 1,NDSD
            IO1 = M(IAMI+7*(NDS-1)+3)
            IF (IO1 .EQ. -21) IO1 = -1
            IO  = MIN(IO,IO1)
 10      CONTINUE
         IF (IOPT(1) .NE. 0) IOPT(1)= IO
         IF (IOPT(2) .NE. 0) IOPT(2)= IO
      END IF
C
C     VERIFIER :
C     -----------
C                1) SI LE MAILLAGE A ETE COLORIE
C
C     NCOUL = 0 : LE TABLEAU DES COULEURS N'EXISTE PAS DANS TAE
C                 LES PAQUETS SONT TOUS DE LONGUEUR LVECT , SAUF
C                 PEUT-ETRE LE DERNIER
C     NCOUL = 1 : LE MAILLAGE EST COLORIE ; RECHERCHE DANS TAE
C                 DE COU,TABLEAU DES COULEURS
C
      CALL TROUVE(NTY,NOMCOU,IACOU,LCOU,N,M)
      IF (IACOU .EQ. 0) THEN
         NCOUL  = 0
      ELSE
         NCOUL  = 1
      END IF
C
C     CALCUL DU NOMBRE DE COULEURS
C     ----------------------------
      IF (NCOUL .EQ. 0) THEN
         NC    = NE/LVECT
         NREST = MOD(NE,LVECT)
         IF (NREST.NE.0) NC = NC+1
      ELSE
         NC     = LCOU-1
         LVECT  = M(IACOU+1)
         DO 8 I = 2,LCOU-1
           LVECT = MAX(LVECT,M(IACOU+I)-M(IACOU+I-1))
 8       CONTINUE
      END IF
C ....................................................................
C
C    CREER LES PREMIERS TABLEAUX DE LA SD TAE
C
C ....................................................................
C
C     TABLEAU LOTA : CONTIENT LES LONGUEURS,NOMS,ADRESSES
C     DES TABLEAUX DECRIVANT LES CONSTANTES DES MATERIAUX
C
      LLOTA  = 12*(M(IAMAI2+2)+2)
      CALL READRE(1,':LOT',IALOTA,LLOTA,M,N)
C
C     INITIALISER LE TABLEAU LOTA
C     ---------------------------
      DO 4 I=1,LLOTA
    4    M(IALOTA+I-1) = 0
C
C     INITIALISER LE COMMON ALTAE
C     ---------------------------
      CALL INICSD(M,'TAE ',NIVTAE,NZTAE,22,NCTAE,IACTAE)
      IF (IEFORC .NE. 0 .AND. IOPT(3) .NE. 0 .AND. (M(IAFORC+3) .NE.
     +    0 .OR. M(IAFORC+7) .NE. 0)) THEN
          IEDIRI = 1
          NTASD  = -NTTAE -1
      ELSE
          IEDIRI = 0
          NTASD  = NTTAE
      END IF
      LXBNL = 0
      CALL  THENE1(M,IOPT,NTACE,M(IAMAIB),M(IAMAIC),NDSM,
     +             M(IALOTA),MFR,NFTAE,NIVTAE,
     +             NTASD,NPROV,NL,L1,L2,NNTAE,NFPOBA,
     +             IEMILI,IEFORC,NTHELA,M(IAXNOD),LXNOD,
     +             NZTAE(2),NZMAIL(2),NCOUL,IACOU,LCOU,LVECT,LTRAV,
     +             LXBNL,ONMASS,ONRAID,ONSECM,ONCNTR,ENERGY,LOI)
C
C     VERIFIER QUE L'ELEMENT FINI SUPPORTE LA COULEUR
C     -----------------------------------------------
      IF (IPAQUE .EQ. 0) THEN
         NC    = NE
         LVECT = 1
      END IF
C
C     LES CONSTANTES QUI INTERVIENNENT DANS LE CALCUL
C
C      IATAE1 = NZTAE(6)    OPTIM
      IATAE2 = NZTAE(9)
C      IATAE3 = NZTAE(12)   OPTIM
      IATAE4 = NZTAE(15)
      IATAE6 = NZTAE(21)
      NE     = M(IATAE2)
      NOE    = M(IATAE2+1)
      NNOMAX = M(IATAE2+3)
      ND     = M(IATAE2+4)
      NDLMAX = M(IATAE2+5)
      NTYELM = M(IATAE2+6)
      LNOET  = M(IATAE2+7)
      NTYTA  = M(IATAE4+1)
      CALL TYPMOT(NTYTA,NBREM1)
      IF(IMPRE .LT. 0) WRITE (IMPRIM,200) (M(IATAE2+I-1),I=1,10),NTHELA
C
C  RESERVER DES TABLEAUX DE TRAVAIL
C  --------------------------------
C  TABLEAU DES ARETES
C  -------------------
      MMFR  = (MFR(4)+MFR(2)+MFR(3))*LVECT
      MFR(2)= MAX(MFR(2),1)
      CALL READRE(1,':NAR',IANAR,MMFR,M,N)
      CALL READRE(NTYTA,'TRAV',IATRAV,LTRAV,M,N)
C
C TABLEAU DES NOS D OPTION (ISOTROPE......)
C ----------------------------------------
      LLOPT  = MMFR+1
      IF ( IEMILI .NE. 0  .AND.  IEFORC .NE. 0 ) LLOPT = 2 * LLOPT
      CALL READRE(1,':NTL',IALOPT,LLOPT*LVECT,M,N)
C
C TABLEAU DES COORDONNEES
C -----------------------
      NTY  = M(IACOO2)
      CALL TYPMOT(NTY,NBREMO)
      LX   = NBNPO*NDIM*NBREMO*LVECT
      CALL READRE(NTY,':  X',IAX,LX,M,N)
C
C     TABLEAU ITA : COMBINAISONS LINEAIRES MASSE-RAIDEUR
C
      IF(NL .NE. 0) THEN
        L    = M(IATAE4)*2
        CALL READRE(NTYTA,':ITA',IAITA,L,M,N)
      END IF
C
C     LE TABLEAU ETRE: CONTIENT DES POINTEURS POUR LES EVENTUELS
C     TABLEAUX DES S.D MILI OU FORC QUI DECRIVENT LES ELEMENTS
C
      CALL READRE(1,':ETR',IAETRE,8,M,N)
C  ------------------------------------------------------------------
C  ----  TRAITER LE CAS DES FORCES DE DIRAC                      ----
C  ------------------------------------------------------------------
      IF (IEDIRI .NE. 0) THEN
C         CONSTRUIRE LA SD NDL1
C         ---------------------
          NNSEG = IINFO('GRAND')
          IF (NOPFI .EQ. 0) THEN
             NFMA1 = 0
          ELSE
             NFMA1 = NFMAIL
          END IF
          NFNDL1 = 0
          NINDL1 = 0
          CALL CONDL1(M,NNSEG,NFMA1,NIVMAI,NFNDL1,NINDL1,LNOET,
     +                NNOMAX,ND,NDLMAX)
          NOE1   = NOE + 1
          NTDL   = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
          LBD    = NTDL * NBREM1*NDSM
          CALL READRE(NTYTA,'BDR'//numalp(nivtae),IABD,LBD,M,N)
C         MISE A JOUR DES TABLEAUX ASSOCIES
          IATAE0 = NZTAE(3)
          IATAE1 = NZTAE(6)
          NT     = M(IATAE0+31)
          IADES  = IATAE1 +22*(NT-1)-1
          M(IADES + 1) = ICHAR4('BDIR')
          M(IADES + 2) = IABD
          M(IADES + 3) = LBD
          M(IADES + 4) = NTYTA
          CALL TRCHTA('TABLEAU B CONTENANT LES MASSES DE DIRAC',
     +                M(IADES+5),18)
C         MISE A ZERO DU TABLEAU BDIR
          IF (NBREM1 .EQ. 1) THEN
              CALL AZEROR(1,NTDL,NDSM,M(IABD))
          ELSE
              CALL AZEROD(1,NTDL,NDSM,M(IABD))
          END IF
C
C         INITIALISER LE TABLEAU ETRE
C
          DO  7 I=1,4
              M(IAETRE+I-1) = 0
              IF(IEMILI .NE. 0) THEN
                 IF(M(IAMILI+3+I) .NE. 0) M(IAETRE+I-1) = 1
              END IF
              M(IAETRE+3+I) = 0
              IF(IEFORC .NE. 0) THEN
                 IF(M(IAFORC+3+I) .NE. 0) M(IAETRE+I+3) = 1
              END IF
    7     CONTINUE
          IF(IMPRE .LT. 0) WRITE (IMPRIM,300) (I,M(IAETRE+I-1),I=1,8)
          CALL THENE3(M,M(IAELEM),IAELEM-1,NE,NCACAR,NCOPNP,NOPFI,NDIM,
     +                NFMAIL,M(IALOPT),LLOPT,M(IAETRE),M(IACOO4),
     +                M(IANAR),M(IAX),M(IAMAIC),M(IAMAIB),IAPTAA,IATYEL,
     +                M(IALOTA),NTYELM,NTYTA,IEMILI,IEFORC,IABD,NPROV,
     +                NTYTA,NZMILI(2),NZFORC(2),FORCE,MILIEU)
      END IF
      IF( IMPRE .NE. 0 ) CALL IMTADE (M,IMPRE,NZTAE(2))
      IF(NFTAE.GT.0) CALL SDSAUV(M,'TAE ',NFTAE,NIVTAE,NZTAE,22,NCTAE,
     +                IACTAE,NME)
      IADUDT = 1
      IF (NTHELA .NE. 0  .AND.  NTHELA .NE. 4) THEN
C        ..........................................................
C        ...                                                    ...
C        ...    CAS D UN PROBLEME DE THERMO ELASTICITE          ...
C        ...                                                    ...
C        ..........................................................
C
C        RESTAURER LA SD DES DEFORMATIONS INITIALES
C        -------------------------------------------
         IAB2 = NZB(9)
         IAB4 = NZB(15)
         NTYB = M(IAB2) 
C
C
C
C   REMPLISSAGE DU TABLEAU DIRECT (SUITE)
C     DIRECT  : TABLEAU CONTENANT DES INFOS SUR LA S.D. B
C                - NFB     : NUMERO D'UNITE LOGIQUE DE LA S.D. B        
C                - NTYB    : TYPE DU TABLEAU B
C                - IAMP    : ADRESSE DU TABLEAU DES NO LOCAUX DES D.L
C                          DANS L ORDRE CROISSANT 
C                - IADLPN  : ADRESSE DU TABLEAU CONTENANT LES POINTEURS
C                          DU NO DU D.L AVANT CHAQUE NOEUD DE L ELEMENT 
C                - LPAGE   : NOMBRE DE MOTS D UNE PAGE
C                - IANPAG  : ADRESSE DES NOMS DES PAGES EN M.C
C                      IANPAG + NBMAPA : ADRESSE DES ADRESSES DES PAGES
C                      IANPAG + NBMAPA*2 : NOS M.S DES PAGES EN M.C
C                - NBMAPA  : NBRE MAX DE PAGES EN M.C DE LA S.D PAGINEE
C                          (1-ERS TABLEAUX EXCEPTES)
C                          ATTENTION : CETTE VALEUR DOIT ETRE COMPRISE 
C                          ENTRE 1 ET 35 SOUS PEINE DE MODIFIER SA 
C                          VALEUR
C                - NN      : NOMBRE DE PAGES DE B ACTUELLEMENT EN M.C
         DIRECT(1) = NFB0
         DIRECT(2) = NTYB
C
C        RESTAURER NDL1, CALCUL DE ND
C        ----------------------------
         CALL CNDLN(M,IANDLN,LNOET,NNOMAX,ND,NDLMAX,NZMAIL(2))
         ND     = M(IAB2+8)
         NOE1   = M(IAMAI3+1)+1
         NTDL   = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
         NDLMAX = ND
         IF ( ND .EQ. 0 ) THEN
            NDLMAX = 0
            DO 9 J=2,NOE1
               NDM    = NDL(J) - NDL(J-1)
               NDLMAX = MAX0(NDLMAX,NDM)
    9       CONTINUE
         END IF
C
C        TABLEAU DE TRAVAIL DUDT
C        -----------------------
         IF (NPROV .EQ. 1) THEN
             NTYDUT = 2
             LDUDT  = NDLMAX*NDSM*NNOMAX
         ELSE
             NTYDUT = IINFO('REEL2')
             CALL TYPMOT(NTYDUT,NBREMD)
             LDUDT  = NDLMAX*NDSM*NNOMAX*NBREMD
         END IF
         CALL READRE(NTYDUT,':DUT',IADUDT,LDUDT,M,N)
         IF (NFB0 .LT. 0) THEN
C           ---------------------------
C           ---  B EN ACCES DIRECT  ---
C           ---------------------------
C
C           DECLARATION DE LA MEMOIRE PAGINEE
C
            NTYB  = M(IAB2)
C
C           TABLEAUX DE TRAVAIL
C           ------------------
            CALL READRE(1,':MP ',IAMP,NNOMAX,M,N)
            CALL READRE(1,':DLP',IADLPN,NNOMAX+1,M,N)
C
C           DECLARATION DE LA MEMOIRE PAGINEE
C           ------------------------------------
            NBMAPA = M(IAB2+5)
            NUMPAG = 2
C            CALL READRE(NTYB,CHAR4(NZB(14)),IAB4,NTDL,M,N)
C            NZB(15) = IAB4
C            NZB(16) = NTDL        
            NB4 = NZB(14)
            CALL OUVDIR(-NFB0,NBPAGE,LPAGE,IPLEC,0,M)
            CALL INITMP(M,NUMPAG,NBMAPA,LPAGE,NTYB,CHAR4(NB4),IAB4,
     +                  IMPRE,NN,IANPAG)
C
C           LECTURE DE LA PREMIERE PAGE
C           ---------------------------
            NPB  = 1
            IA   = M(IANPAG+NBMAPA)
            M(IANPAG+2*NBMAPA) = 1
            CALL LECDIR(-NFB0,NZB(1)+NPB,M(IA))
C
C
C   REMPLISSAGE DU TABLEAU DIRECT (SUITE)
            DIRECT(3) = IAMP
            DIRECT(4) = IADLPN
            DIRECT(5) = LPAGE
            DIRECT(6) = IANPAG
            DIRECT(7) = NBMAPA
            DIRECT(8) = NN
C
         END IF
      END IF
C
C     LE TABLEAU LCPT : PERMET DE COMPTER LES ELEMENTS DE TYPE NTYE
C
      CALL READRE(1,':LCP',IALCPT,NTYELM,M,N)
      END
