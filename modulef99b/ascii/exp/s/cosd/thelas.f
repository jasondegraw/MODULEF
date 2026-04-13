      SUBROUTINE THELAS(M,XM,DM,NFMAIL,NIVMAI,NFCOOR,NIVCOO,IEMILI,
     +                  NFMILI,NIVMIL,IEFORC,NFFORC,NIVFOR,NFTAE,NIVTAE,
     +                  NTTAE,IOPT,NL,L1,L2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NIB0,NFNDL1,NINDL1)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES DIFFERENTS  TABLEAUX ELEMENTAIRES ( MASSE RIGIDITE
C  ---   SECONDS MEMBRES CONTRAINTES ) DANS LA RESOLUTION D'UN PROBLEME
C        DE THERMIQUE OU D'ELASTICITE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    M,XM,DM   : SUPER TABLEAU DE TRAVAIL
C     NF SUIVI DU NOM DU FICHIER INDIQUE LE SUPPORT DE LA S.D
C     NIV SUIVI DES 3 PREMIERES LETTRES DU NOM DE LA S.D SON NIVEAU
C    NFTAE > 0   OBLIGATOIREMENT
C    IEMILI     : EXISTENCE DE LA S.D MILI ( 1 EXISTE . 0 SINON )
C    IEFORC     : EXISTENCE DE LA S.D FORC ( 1 EXISTE . 0 SINON )
C    NTTAE      : NOMBRE DE TABLEAUX ASSOCIES A LA S.D TAE
C    IOPT       : OPTION DE CALCUL
C           IOPT(1) = 0 PAS DE MATRICE DE MASSE
C                     1 MATRICE DE MASSE
C           IOPT(2) = 0 PAS DE MATRICE DE RAIDEUR
C                     1 SINON
C           IOPT(3) = 0 PAS DE SECOND  MEMBRE
C                     NDSM SINON
C           IOPT(4) = 0 PAS DE CONTRAINTES (FLUX)
C                     1 SINON
C    NL         : NOMBRE DE COMBINAISONS LINEAIRES MASSE/RAIDEUR
C    L1,L2      : TABLEAUX DE DIMENSION NL DONNANT LES VALEURS
C                 SUCCESSIVES DE L1 ET L2 DANS LE CAS DES COMBINAISONS
C                 LINEAIRES MASSE RAIDEUR
C    NNTAE      : NOM DU TABLEAU ASSOCIE PAR PROGRAMME A LA S.D TAE
C                 QUAND NL EST NON NUL
C    NPROV      : 1 THERMIQUE
C                 2 ELASTICITE
C    NFPOBA     : FICHIER EN ACCES DIRECT,SUPPORT DES VALEURS DES
C                 FONCTIONS DE BASE AUX POINTS D INTEGRATION
C    NTHELA     : INDICATEUR POUR LA THERMO-ELASTICITE
C                  0 PAS DE TRAITEMENT THERMO-ELASTIQUE
C                  1 THERMIQUE + DEFORMATIONS INITIALES
C                  2 ELASTICITE + CONTRIBUTION THERMIQUE
C                  3 ELAS + THER + CONTRAINTES INITIALES
C                  4 ELASTICITE + CONTRAINTES INITIALES
C    NF(NI)B0   : S.D DES DEFORMATIONS INITIALES
C    NF(NI)NDL1 : S.D NDL1 QUI POINTE SUR CE B
C ......................................................................
C     PROGRAMMEUR : MARINA VIDRASCU  ** INRIA **  1982
C ......................................................................
      CHARACTER*4 CHAR4
      DOUBLE PRECISION L1,L2
      DIMENSION M(*),XM(*),DM(*),MFR(4),L1(*),L2(*),IOPT(*),
     +        NZMAIL(67),NZTAE(22),NZCOOR(16),NZMILI(34),NZFORC(34)
     +        ,NZB(16),LIAXEN(2)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALTAE/NETAE,NTAE1,IATAE1,LTAE1,   NTAE0,IATAE0,LTAE0,
     +                   NTAE2,IATAE2,LTAE2,   NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,   NNONO,IANONO,LNONO,
     +                   NTAE5,IATAE5,LTAE5
      COMMON/ALMAIL/NEMAIL,
     +  NMAI1,IAMAI1,LMAI1,NMAI0,IAMAI0,LMAI0,NMAI2,IAMAI2,LMAI2,
     +  NMAI3,IAMAI3,LMAI3,NTSIF,IATSIF,LTSIF,NMAI4,IAMAI4,LMAI4,
     +  NMAI5,IAMAI5,LMAI5,NNDLA,IANDLA,LNDLA,NMAI6,IAMAI6,LMAI6,
     +  NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,NNCTE,IANCTE,LNCTE,
     +  NNCEL,IANCEL,LNCEL,NNNOT,IANNOT,LNNOT,NNPTE,IANPTE,LNPTE,
     +  NNTAC,IANTAC,LNTAC,NPTNO,IAPTNO,LPTNO,NPTPO,IAPTPO,LPTPO,
     +  NPTAA,IAPTAA,LPTAA,NTYEL,IATYEL,LTYEL,NCRNP,IACRNP,LCRNP,
     +  NELEM,IAELEM,LELEM
      COMMON/ALCOOR/NECOOR,NCOO1,IACOO1,LCOO1,   NCOO0,IACOO0,LCOO0,
     +                     NCOO2,IACOO2,LCOO2,   NCOO3,IACOO3,LCOO3,
     +                     NCOO4,IACOO4,LCOO4
      COMMON/ALMILI/NEMILI,NMIL1,IAMIL1,LMIL1,   NMIL0,IAMIL0,LMIL0,
     +                     NMILI,IAMILI,LMILI,   NMIL2,IAMIL2,LMIL2,
     +                     NMIL3,IAMIL3,LMIL3,   NMIL4,IAMIL4,LMIL4,
     +                     NMIL5,IAMIL5,LMIL5,   NMIL6,IAMIL6,LMIL6,
     +                     NMIL7,IAMIL7,LMIL7,   NMIL8,IAMIL8,LMIL8,
     +                     NMIL9,IAMIL9,LMIL9
      COMMON/ALFORC/NEFORC,NFOR1,IAFOR1,LFOR1,   NFOR0,IAFOR0,LFOR0,
     +                     NFORC,IAFORC,LFORC,   NFOR2,IAFOR2,LFOR2,
     +                     NFOR3,IAFOR3,LFOR3,   NFOR4,IAFOR4,LFOR4,
     +                     NFOR5,IAFOR5,LFOR5,   NFOR6,IAFOR6,LFOR6,
     +                     NFOR7,IAFOR7,LFOR7,   NFOR8,IAFOR8,LFOR8,
     +                     NFOR9,IAFOR9,LFOR9
      COMMON/ALB/NEB,NB0,IAB0,LB0, NB1,IAB1,LB1, NB2,IAB2,LB2,
     +               NB3,IAB3,LB3 , NB4,IAB4,LB4
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,NWW(1020)
      COMMON/ELFINI/NELFI(256)
      EQUIVALENCE (NETAE,NZTAE(1)),(NEMAIL,NZMAIL(1)),
     +            (NECOOR,NZCOOR(1)),(NEMILI,NZMILI(1)),
     +            (NEFORC,NZFORC(1)),(NEB,NZB(1))
      DATA NAXENO,LIAXEN /2,200035,200052/
C
      IMPRIM = IINFO('I')
      IF(IMPRE.NE.0) WRITE (IMPRIM,100) NTITRE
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
C
C INITIALISATION DU COMMON ELFINI PAR 1 ER ENREGISTREMENT DE NFPOBA
C
C ACCES EN LECTURE UNIQUEMENT
C
      IPROT = 1
      IF(NFPOBA .LT. 0) THEN
         CALL OUVDIR(-NFPOBA,NBPPOB,LPAGPO,IPLEPO,IPROT,M)
         CALL LECDIR(-NFPOBA,1,NELFI)
      END IF
C
C  ADRESSER LA S.D. MAIL
C  ---------------------
      CALL SDREST(M,'MAIL',NFMAIL,NIVMAI,NZMAIL,67,
     +            NCMAIL,IACMAI)
      NDIM   = M(IAMAI2)
      NCACAR = M(IAMAI2+6)
      NOPFI  = M(IAMAI2+11)
      NCOPNP = M(IAMAI2+7)
      NBNPO  = 0
      NTYELM = M(IAMAI2+2)
      DO 1 I=1,NTYELM
    1      NBNPO = MAX0(NBNPO,M(IANPTE+I-1))
C
C  ADRESSER LA S.D. COOR
C  ----------------------
      CALL SDREST(M,'COOR',NFCOOR,NIVCOO,NZCOOR,16,
     +            NCCOOR,IACCOO)
C
      IF(NFCOOR .GT. 0) READ(NFCOOR) LE,(M(IACOO4+I-1),I=1,LE)
      IF (NPROV .EQ. 2) THEN
         DO 2 K=1,NAXENO
         DO 2 J=1,NTYELM
            IF(LIAXEN(K) .EQ. M(IANCTE+4*J-1)) THEN
               CALL TRAXND(M,NXNOD,NTYNOD,IAXNOD,LXNOD)
               GO TO 3
            END IF
    2    CONTINUE
      END IF
C
C  ADRESSER  LA  S.D. MILI
C  ------------------------
    3 IF(IEMILI .NE. 0)
     +   CALL SDREST(M,'MILI',NFMILI,NIVMIL,NZMILI,34,NCMILI,IACMIL)
C
C  ADRESSER  LA  S.D. FORC
C  --------------------------
      IF(IEFORC .NE. 0) THEN
         CALL SDREST(M,'FORC',NFFORC,NIVFOR,NZFORC,34,NCFORC,IACFOR)
         NDSM   = M(IAFORC+8)
      ELSE
         NDSM = IOPT (3)
      END IF
C
C
C  LES PREMIERS  TABLEAUX  DE LA S.D. TAE
C
      NTACE  = NTA
C
C ADRESSER LE TABLEAU LOTA QUI CONTIENT LES LONGUEURS,NOMS,ADRESSES
C DES TABLEAUX DECRIVANT LES CONSTANTES DES MATERIAUX
C
      LLOTA  = 12*(M(IAMAI2+2)+2)
      IALOTA = 0
      CALL ADRESS(1,':LOT',IALOTA,LLOTA,M)
C
C  INITIALISER LE TABLEAU LOTA
C
      DO 4 I=1,LLOTA
    4    M(IALOTA+I-1) = 0
C
C    INITIALISER LE COMMON ALTAE
C
      CALL INICSD(M,'TAE ',NIVTAE,NZTAE,22,NCTAE,IACTAE)
C ....................................................................
C
C    CREER LES PREMIERS TABLEAUX DE LA SD TAE
C
C ....................................................................
      IF (IEFORC .NE. 0 .AND. IOPT(3) .NE. 0 .AND. (M(IAFORC+3) .NE.
     +    0 .OR. M(IAFORC+7) .NE. 0)) THEN
          IEDIRI = 1
          NTASD  = -NTTAE -1
      ELSE
          IEDIRI = 0
          NTASD  = NTTAE
      END IF
      CALL  THERM1(M,IOPT,NTACE,M(IANCTE),M(IANCEL),NDSM,
     +             M(IALOTA),MFR,NFTAE,NIVTAE,
     +             NTASD,NPROV,NL,L1,L2,NNTAE,NMETAE,NFPOBA,
     +             IEMILI,IEFORC,NTHELA,M(IAXNOD),LXNOD)
C
C     LES CONSTANTES QUI INTERVIENNENT DANS LE CALCUL
C
      NE    = M(IATAE2)
      NOE   = M(IATAE2+1)
      NNOMAX= M(IATAE2+3)
      ND    = M(IATAE2+4)
      NDLMAX= M(IATAE2+5)
      NTYELM= M(IATAE2+6)
      LNOET = M(IATAE2+7)
      IF(IMPRE .LT. 0) WRITE (IMPRIM,200) (M(IATAE2+I-1),I=1,10),NTHELA
C
C  RESERVER DES TABLEAUX DE TRAVAIL
C  --------------------------------
C  TABLEAU DES ARETES
C  -------------------
      IANAR = 0
      MMFR  = MFR(4)+MFR(2)+MFR(3)
      MFR(2)= MAX0(MFR(2),1)
      CALL ADRESS(1,':NAR',IANAR,MMFR,M)
C
C TABLEAU DES NOS D OPTION (ISOTROPE......)
C ----------------------------------------
      IALOPT = 0
      LLOPT  = MMFR+1
      IF ( IEMILI .NE. 0  .AND.  IEFORC .NE. 0 ) LLOPT = 2 * LLOPT
      CALL ADRESS(1,':NTL',IALOPT,LLOPT,M)
C
C TABLEAU DES COORDONNEES
C -----------------------
      IAX  = 0
      NTY  = M(IACOO2)
      CALL TYPMOT(NTY,NBREMO)
      LX   = NBNPO*NDIM*NBREMO
      CALL ADRESS(NTY,':  X',IAX,LX,M)
C
C  POUR LA MATRICE DE RAIDEUR (FLUX,CONTRAINTES)
C
      NTYTA = M(IATAE4+1)
      CALL TYPMOT(NTYTA,NBREM1)
C
C RESERVER LES TABLEAUX DE TRAVAIL
C --------------------------------
C MISE A JOUR DU TABLEAU POINT EN CAS DE MASSES DE DIRAC
C
      IF (IEDIRI .NE. 0) THEN
         DO 41 I = 1,NTYELM
           IF (M(IALOTA -1 +12*I) .EQ. 0) THEN
            IF (NPROV .EQ. 1) THEN
               M(IALOTA-1+12*I) = NBREM1*NDSM
            ELSE
               M(IALOTA-1+12*I) = NDLMAX*NBREM1*NDSM
            END IF
           ENDIF
   41    CONTINUE
      END IF
C LES NOMS:
C
      IADEB = IALOTA+12*(NTYELM+1)-1
C
      M(IADEB+1) = ICHAR4(':MVO')
      M(IADEB+2) = ICHAR4(':MSU')
      M(IADEB+3) = ICHAR4(':MAR')
      M(IADEB+4) = ICHAR4(':MPO')
C
      CALL TRTATA(M(IADEB),M(IADEB+4),4)
C
      M(IADEB+9)  = ICHAR4(':SVO')
      M(IADEB+10) = ICHAR4(':SSU')
      M(IADEB+11) = ICHAR4(':SAR')
      M(IADEB+12) = ICHAR4(':SPO')
C
      IADE1 = IALOTA+NTYELM*12-1
C
      DO 6 I=1,4
         II  = I+4
         III = I+8
         LL1 = 0
         LL2 = 0
         LL3 = 0
         DO 5 J=1,NTYELM
            IAAA = IALOTA+12*J-13
            LL1  = MAX0(LL1,ABS(M(IAAA+I)))
            LL2  = MAX0(LL2,ABS(M(IAAA+II)))
            LL3  = MAX0(LL3,ABS(M(IAAA+III)))
    5    CONTINUE
         L = (LL1+LL2)*MFR(I)
         IF(L .NE. 0) THEN
            CALL READRE(NTYTA,CHAR4(M(IADEB+I)),M(IADE1+I),L,M,N)
            M(IADE1+II) = M(IADE1+I)+LL1
         END IF
         IF(LL3 .NE. 0)
     +      CALL READRE(NTYTA,CHAR4(M(IADEB+III)),M(IADE1+III),
     +      LL3*MFR(I),M,N)
    6 CONTINUE
C
C  TABLEAU ITA POUR LES COMBINAISONS LINEAIRES MASSE-RAIDEUR
C
      IF(NL .NE. 0) THEN
        L    = M(IATAE4)*2
        IAITA= 0
        CALL ADRESS(NTYTA,':ITA',IAITA,L,M)
      END IF
C
C RESERVER LE TABLEAU DE TRAVAIL ETRE
C CE TABLEAU CONTIENT DES POINTEURS POUR LES EVENTUELS
C TABLEAUX DES S.D MILI OU FORC QUI CONTIENNENT LES RENSEIGNEMENTS
C SUR LES ELEMENTS
C
      IAETRE = 0
      CALL ADRESS(1,':ETR',IAETRE,8,M)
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
          IABD   = 0
          LBD    = NTDL * NBREM1*NDSM
          CALL READRE(NTYTA,'BDIR',IABD,LBD,M,N)
C         MISE A JOUR DES TABLEAUX ASSOCIES
          NT     = M(IATAE1+31)
          IADES  = IATAE0 +22*(NT-1)-1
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
C
C         ----- BOUCLE SUR LES ELEMENTS -----
          IA     = IAELEM - 1
          NN1    = 7
          IF(NCACAR .EQ. 0) NN1 = 6
          DO 8 I =1,NE
               IF (NOPFI .NE. 0) THEN
                  IA = IAELEM - 1
                  READ(NFMAIL) LE, (M(IA+K),K=1,LE)
               END IF
               IND = NN1
               IF(NCOPNP .NE. 1) IND = IND+M(IA+NN1)+1
               NPO = M(IA+IND)
               IAC = IA +1
               CALL THERM3(M,XM,M(IAC),IA,NN1,NCOPNP,NDIM,M(IALOPT),
     +                     M(IAETRE),IACOO4,M(IANAR),M(IAX),IAPTAA,
     +                     IATYEL,IANCEL,M(IANCTE),NPO,M(IALOTA),
     +                     NTYELM,NTYTA,IEMILI,IEFORC,IABD,NPROV,NTYTA)
    8     CONTINUE
      END IF
      IF( IMPRE .NE. 0 ) CALL IMTADE (M,IMPRE,NZTAE(2))
      CALL SDSAUV(M,'TAE ',NFTAE,NIVTAE,NZTAE,22,NCTAE,IACTAE,
     +                NME)
      IADUDT = 1
      IF(NTHELA .EQ. 0  .OR.  NTHELA .EQ. 4) GO TO 14
C ....................................................................
C
C     CAS D UN PROBLEME DE THERMO ELASTICITE
C
C ....................................................................
C
C     RESTAURER LA SD DES DEFORMATIONS INITIALES
C
      CALL SDREST(M,'B   ',NFB0,NIB0,NZB,16,NCB,ICB)
      NTYB = M(IAB2)
      IF(NFB0.GT.0) READ(NFB0) LE,(M(IAB4+I-1),I=1,LE)
C
C     RESTAURER NDL1
C
C     CALCUL DE ND
C
      IANDLN = 0
      CALL CNDLN(M,IANDLN,LNOET,NNOMAX,ND,NDLMAX,NZMAIL(2))
      ND  = M(IAB2+8)
      NOE1=M(IAMAI3+1)+1
      NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
      NDLMAX = ND
      IF ( ND .NE. 0 ) GO TO 10
      NDLMAX = 0
      DO 9 J=2,NOE1
         NDM    = NDL(J) - NDL(J-1)
         NDLMAX = MAX0(NDLMAX,NDM)
    9 CONTINUE
   10 CONTINUE
C
C     TABLEAU DE TRAVAIL DUDT
C
      GO TO (11,12),NPROV
   11 NTYDUT = 2
      LDUDT  = NDLMAX*NDSM*NNOMAX
      GO TO 13
   12 NTYDUT = 5
      LDUDT  = NDLMAX*NDSM*2*NNOMAX
   13 CONTINUE
      IADUDT = 0
      CALL READRE(NTYDUT,':DUT',IADUDT,LDUDT,M,N)
C
C     B EN ACCES DIRECT
C     ----------------
      IF(NFB0 .GE. 0) GO TO 14
C
C     DECLARATION DE LA MEMOIRE PAGINEE
C
      NTYB  = M(IAB2)
C
C   TABLEAUX DE TRAVAIL
C    ------------------
      IAMP = 0
      CALL ADRESS(1,':MP ',IAMP,NNOMAX,M)
C
      IADLPN = 0
      CALL ADRESS(1,':DLP',IADLPN,NNOMAX+1,M)
C
C DECLARATION DE LA MEMOIRE PAGINEE
C ------------------------------------
      NBMAPA = M(IAB2+5)
      NUMPAG = 2
      CALL OUVDIR(-NFB0,NBPAGE,LPAGE,IPLEC,0,M)
      CALL INITMP(M,NUMPAG,NBMAPA,LPAGE,NTYB,CHAR4(NB4),IAB4,IMPRE,
     +   NN,IANPAG)
C
C  LECTURE DE LA PREMIERE PAGE
C
      NPB  = 1
      IA   = M(IANPAG+NBMAPA)
      M(IANPAG+2*NBMAPA) = 1
      CALL LECDIR(-NFB0,NEB+NPB,M(IA))
   14 CONTINUE
C
C ADRESSER LE TABLEAU LCPT
C CE TABLEAU PERMET DE COMPTER LES ELEMENTS DE TYPE NTYE
C
      IALCPT = 0
      CALL ADRESS(1,':LCP',IALCPT,NTYELM,M)
C
C         INITIALISER LE TABLEAU ETRE
C
          DO  15 I=1,4
              M(IAETRE+I-1) = 0
              IF(IEMILI .NE. 0) THEN
                 IF(M(IAMILI+3+I) .NE. 0) M(IAETRE+I-1) = 1
              END IF
              M(IAETRE+3+I) = 0
              IF(IEFORC .NE. 0) THEN
                 IF(M(IAFORC+3+I) .NE. 0) M(IAETRE+I+3) = 1
              END IF
   15     CONTINUE
          IF(IMPRE .LT. 0) WRITE (IMPRIM,300) (I,M(IAETRE+I-1),I=1,8)
C
C INITIALISER LE TABLEAU LCPT
C
      DO 16 I=1,NTYELM
   16    M(IALCPT+I-1)=0
      IA  = IAELEM-1
      NN1 = 7
      IF(NCACAR .EQ. 0) NN1 = 6
      NOAPAG = 1
C              *****************************
C              *  BOUCLE SUR LES ELEMENTS  *
C              *****************************
C
      IF (NOPFI .NE. 0) THEN
C
C    ON RESTITUE DE NOUVEAU  LA STRUCTURE MAIL DE MANIERE A CE POSITIONN
C    SUR L' ENREGISTREMENT DESCRIPTIF DU PREMIER ELEMENT
        CALL SDREST(M,'MAIL',NFMAIL,NIVMAI,NZMAIL,67,
     +            NCMAIL,IACMAI)
      ENDIF
      DO  19  I=1,NE
          IF(NOPFI.EQ.0) GO TO 17
          IA  = IAELEM-1
          READ(NFMAIL) LE,(M(IA+K),K=1,LE)
   17     CONTINUE
          IND = NN1
          IF(NCOPNP .NE. 1) IND = IND+M(IA+NN1)+1
          NPO = M(IA+IND)
          IF(IMPRE .LT. -3) WRITE (IMPRIM,400) IA,NPO
C
          IF ( NTHELA .NE. 0  .AND.  NTHELA .NE. 4 )
     +              CALL CRDUDT(M,M,M(IA+NN1),M(IA+NN1+1),
     +                          NDSM,M(IATAE4+1),NTYB,M(IAB4),M(IAB4),
     +                          NOAPAG,M(IAMP),M(IADLPN),NFB0,NEB,LPAGE,
     +                          M(IAB2+5),M(IAB3),M(IANPAG+2*NBMAPA),NN,
     +                          M(IANPAG+NBMAPA),M(IADUDT),M(IADUDT))
C
C  INITIALISER LES INDICATEURS DU COMMON THELA0
C
          INDICV = 0
          INDICS = 0
          INDICA = 0
          INDICP = 0
          DO 18 II=1,6
             NWW(II) = 0
   18     CONTINUE
C
C TRAITEMENT DE L ELEMENT
C -----------------------
          CALL THERM2(M,XM,M(IA+1),IA,NN1,NFTAE,NMETAE,NCOPNP,
     +         NDIM,M(IALOPT),
     +         M(IAETRE),IACOO4,IOPT,M(IANAR),M(IAX),IAPTAA,IATYEL,
     +         IANCEL,M(IANCTE),NPO,M(IAITA),M(IATAE5),
     +         M(IALOTA),NTYELM,NTYTA,NL,L1,L2,M(IALCPT),NPROV,NFPOBA,
     +         IEMILI,IEFORC,NTHELA,M(IADUDT),M(IAXNOD),LXNOD,NTYTA)
C --------------------------
C
C     LE CALCUL DE L'ADRESSE DANS LE CAS NOPFI=0 EST FAIT DANS LE S.P
C
   19 CONTINUE
C
C    FERMER LE FICHIER NFPOBA
C
C     TUER LES TABLEAUX DE TRAVAIL
      IF(NL .NE. 0) CALL TUER(':ITA',M)
      CALL TUER(':NTL',M)
      CALL TUER(':ETR',M)
      CALL TUER(':LOT',M)
      CALL TUER(':NAR',M)
      CALL TUER(':  X',M)
      CALL TUER(':LCP',M)
      IF ( NTHELA .EQ. 0  .OR.  NTHELA .EQ. 4 ) GO TO 20
      CALL TUER(':DUT',M)
      IF(NFB0 .GE. 0) GO TO 20
      CALL TUER(':MP ',M)
      CALL TUER(':DLP',M)
   20 CONTINUE
      IADEB =IALOTA+12*(NTYELM+1)-1
      DO 21 I=1,4
         CALL TUER(CHAR4(M(IADEB+I)),M)
         CALL TUER(CHAR4(M(IADEB+I+8)),M)
   21 CONTINUE
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,500)
C
C 100 FORMAT(1X,78('&')/' MODULE THELAS : ',20A4)                       #GB
C 200 FORMAT('     NE :',I5,'    NOE :',I5,'   NTACE :',I5,             #GB
C    +       ' NNOMAX :',I5,'     ND :',I5,'  NDLMAX :',I5,/,           #GB
C    +       ' NTYELM :',I5,'  LNOET :',I5,'   NPROV :',I5,             #GB
C    +       '   NOPT :',I5,' NTHELA :',I5)                             #GB
C 300 FORMAT(8('  ETRE(',I1,') = ',I2))                                 #GB
C 400 FORMAT('     IA :',I5,'    NPO :',I5)                             #GB
C 500 FORMAT(' END OF MODULE THELAS '/1X,78('&')/)                      #GB
C
  100 FORMAT(1X,78('&')/' MODULE THELAS : ',20A4)                       #F
  200 FORMAT('     NE :',I5,'    NOE :',I5,'   NTACE :',I5,             #F
     +       ' NNOMAX :',I5,'     ND :',I5,'  NDLMAX :',I5,/,           #F
     +       ' NTYELM :',I5,'  LNOET :',I5,'   NPROV :',I5,             #F
     +       '   NOPT :',I5,' NTHELA :',I5)                             #F
  300 FORMAT(8('  ETRE(',I1,') = ',I2))                                 #F
  400 FORMAT('     IA :',I5,'    NPO :',I5)                             #F
  500 FORMAT(' FIN DU MODULE THELAS '/1X,78('&')/)                      #F
C
      END
