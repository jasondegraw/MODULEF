      SUBROUTINE THEASS(M,NFMAIL ,NIVMAI,NFCOOR,NIVCOO,IEMILI,
     +                  NFMILI,NIVMIL,IEFORC,NFFORC,NIVFOR,NIVTAE,
     +                  NTTAE,IOPT,NL,L1,L2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NIB0,NFNDT1,NINDT1,LVECT,NOMCOU,
     +                  ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU,
     +                  NFNDL1,NINDL1,NFMUA,NIMUA,NFMUAS,NIMUAS,
     +                  NFB,NIB,NTB)

C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL ET ASSEMBLAGEDES DIFFERENTS  TABLEAUX ELEMENTAIRES 
C  ---   ( MASSE RIGIDITESECONDS MEMBRES CONTRAINTES ) 
C        DANS LA RESOLUTION D'UN PROBLEMEDE THERMIQUE OU D'ELASTICITE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    M,         : SUPER TABLEAU DE TRAVAIL
C    NF....     : LE SUPPORT DE LA S.D
C    NIV..      : SON NIVEAU
C                 NFTAE > 0   OBLIGATOIREMENT
C    IEMILI     : EXISTENCE DE LA S.D MILI ( 1 EXISTE . 0 SINON )
C    IEFORC     : EXISTENCE DE LA S.D FORC ( 1 EXISTE . 0 SINON )
C    NTTAE      : NOMBRE DE TABLEAUX ASSOCIES A LA S.D TAE
C    IOPT       : OPTION DE CALCUL
C                 IOPT(1) = 0 PAS DE MATRICE DE MASSE
C                           1 MATRICE DE MASSE
C                 IOPT(2) = 0 PAS DE MATRICE DE RAIDEUR
C                           1 SINON
C                 IOPT(3) = 0 PAS DE SECOND  MEMBRE
C                           NDSM SINON
C                 IOPT(4) = 0 PAS DE CONTRAINTES (FLUX)
C                           1 SINON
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
C    NF(NI)NDT1 : S.D NDL1 QUI POINTE SUR CE B
C    LVECT      : LONGUEUR DES VECTEURS
C    NOMCOU     : NOM DU TABLEAU DES COULEURS 
C    ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU 
C                 PROGRAMMES A FOURNIR EN EXTERNAL
C    NF(NI)NDL1 : S.D NDL1 QUI POINTE SUR CE B
C    NF(NI)MUA  : NUM D'UNITE LOGIQUE ET NIVEAU DE LA S.D MUA D'ENTREE
C    NF(NI)MUAS : NUM D'UNITE LOGIQUE ET NIVEAU DE LA S.D MUA DE SORTIE
C    NFB,NIB,NTB: NUM D'UNITE LOGIQUE ET NIVEAU DE LA S.D B DE SORTIE
C
C ......................................................................
C     PROGRAMMEUR : MARINA VIDRASCU  ** INRIA **  1993
C ......................................................................
      PARAMETER (LDI = 8 )
      CHARACTER*4 CHAR4,NOMCOU,KINFO*80,NTITR*80,numalp*1
      DOUBLE PRECISION L1,L2
      DIMENSION M(*),L1(NL),L2(NL),IOPT(4),
     +        NZMAIL(67),NZTAE(22),NZCOOR(16),NZMILI(34),NZFORC(34)
     +        ,NZB(16),NZB0(16),NZMUA(19),IDIREC(LDI) 
      COMMON/PAQUET/IPAQUE
      COMMON/ELFINI/NELFI(256)
      EXTERNAL ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU,THENE1
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      NTITR  =  KINFO('TITRE')
      IF(IMPRE.NE.0) WRITE (IMPRIM,100) NTITR 
C
C  ADRESSER LA S.D. MAIL
C  ---------------------
      CALL SDREST(M,'MAIL',NFMAIL,NIVMAI,NZMAIL,67,NCMAIL,IACMAI)
      IAMAI2 = NZMAIL(9)
      IAMAI3 = NZMAIL(12)
      IAMAIB = NZMAIL(36)
      IAMAIC = NZMAIL(39)
      IAMAIE = NZMAIL(45)
      NE     = M(IAMAI3)
      NDIM   = M(IAMAI2)
      NCACAR = M(IAMAI2+6)
      NOPFI  = M(IAMAI2+11)
      NCOPNP = M(IAMAI2+7)
      NTYELM = M(IAMAI2+2)
C
C  ADRESSER LA S.D. COOR
C  ----------------------
      CALL SDREST(M,'COOR',NFCOOR,NIVCOO,NZCOOR,16,NCCOOR,IACCOO)
      IACOO2 = NZCOOR(9)
      IACOO4 = NZCOOR(15)
C                
      IF(NFCOOR .GT. 0) READ(NFCOOR) LE,(M(IACOO4+I-1),I=1,LE)
C
C  ADRESSER  LA  S.D. MILI
C  ------------------------
    3 IF(IEMILI .NE. 0) THEN
         CALL SDREST(M,'MILI',NFMILI,NIVMIL,NZMILI,34,NCMILI,IACMIL)
         IAMILI = NZMILI(9)
C
C        CALCUL DE L'OPTION (ISO,ANISO....)
C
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
C  ADRESSER  LA  S.D. FORC
C  --------------------------
      IF(IEFORC .NE. 0) THEN
         CALL SDREST(M,'FORC',NFFORC,NIVFOR,NZFORC,34,NCFORC,IACFOR)
         IAFORC = NZFORC(9)
         NDSM   = M(IAFORC+8)
      ELSE
         NDSM = IOPT (3)
      END IF
C
      IF (NTHELA .NE. 0  .AND.  NTHELA .NE. 4) THEN
C        ..........................................................
C        ...                                                    ...
C        ...    CAS D UN PROBLEME DE THERMO ELASTICITE          ...
C        ...                                                    ...
C        ..........................................................
C
C        RESTAURER LA SD DES DEFORMATIONS INITIALES
C        -------------------------------------------
         WRITE(IMPRIM,110)
         STOP
         CALL SDREST(M,'B   ',NFB0,NIB0,NZB0,16,NCB,ICB)
         IAB4 = NZB0(15)
         IF(NFB0.GT.0) READ(NFB0) LE,(M(IAB4+I-1),I=1,LE)
C
      ENDIF
C    LES EXTERNAL LOI ET ENERGY NE SONT PAS UTILISES ICI. A METTRE????
C     
      LXBNL = 0
      NFTAE = 0
      CALL THEINI(M,NFMAIL,NIVMAI,NZMAIL,NZCOOR,IEMILI,NZMILI,
     +                  IEFORC,NZFORC,NDSM,NFTAE,NIVTAE,NZTAE,
     +                  NTTAE,IOPT,NL,L1,L2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NZB0,NFNDT1,NINDT1,LVECT,NC,NCOUL,
     +                  ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU,
     +                   ENERGY,LOI,THENE1,LXBNL,IDIREC,LDI,
     +                  NOMCOU,IACOU,IANAR,MMFR,IATRAV,LTRAV,IALOPT,
     +                  LLOPT,IAX,IAITA,IALCPT,IADUDT,IAETRE,IALOTA,
     +                  IAXNOD,LXNOD)
      IF (IPAQUE .EQ. 0) THEN
         NC    = NE
         LVECT = 1 
         KI    = 1
      ELSE
         KI    = 2
      END IF
      IATAE4 = NZTAE(15)
      IATAE6 = NZTAE(21)
      NTYTA  = M(IATAE4+1)
C
C     ADRESSAGE DE LA S.D.E MUA .
C     -------------------------
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      IF ( NIMUA .NE. NIMUAS ) THEN
         CALL COPISD(M,'MUA ',5,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,ICMUAS)
         CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
      ELSE
         NCMUAS = NCMUA
         ICMUAS = ICMUA
      END IF
      IAMUA2 = M(ICMUAS+8)
      NCODSA = M(IAMUA2+5)
      LBDPDL = M(IAMUA2+7)
      IAMUA0 = M(ICMUAS+2)
      IAMUA4 = M(ICMUAS+14)
      LMUA5        = M(IAMUA2+3)
      M(ICMUAS+18) = LMUA5
      CALL READRE(NTYTA,CHAR4(M(ICMUAS+16)),M(ICMUAS+17),LMUA5,M,LE)
      IAMUA5       = M(ICMUAS+17)
      M(IAMUA2)    = NTYTA
      M(IAMUA2+11) = 1
      M(IAMUA0+30) = 1
C
C
C     ADRESSAGE DE LA S.D.S B
C     -----------------------
      IATAE2 = NZTAE(9)
      IATAE3 = NZTAE(12)
      NOE    = M(IATAE2+1)
      NNOMAX = M(IATAE2+3)
      ND     = M(IATAE2+4)
      NDLMAX = M(IATAE2+5)
      NTDL   = LRNDL1(NOE+1,M,ND,NOE+1,NFNDL1)
      CALL INICSD(M,'B   ',NIB,NZB,16,NCB,ICB)
      NZB(4) = 32
      CALL READRE(1,CHAR4(NZB(2)),NZB(3),NZB(4),M,I)
      CALL INTAB0('B   ',NIB,NTB,M(NZB(3)))
      IF ( NTB .GT. 0 ) CALL COTASD(M,NTB,NTB,NZB(5),NZB(6),NZB(7))
C
      NZB(10) = 11
      CALL READRE(1,CHAR4(NZB(8)),IAB2,NZB(10),M,I)
      NZB(9)    = IAB2
      M(IAB2)   = NTYTA
      M(IAB2+1) = 2
      M(IAB2+2) = NDSM
      M(IAB2+3) = NTDL
      M(IAB2+4) = 1
      M(IAB2+5) = 1
      M(IAB2+6) = NOE
      M(IAB2+7) = 1
      M(IAB2+8) = ND
      M(IAB2+9) = NTDL
      M(IAB2+10)= -1
C
      NZB(13) = 2
      CALL READRE(1,CHAR4(NZB(11)),IAB3,NZB(13),M,I)
      NZB(12)   = IAB3
      M(IAB3)   = 0
      M(IAB3+1) = NTDL
C     
      CALL TYPMOT(NTYTA,NBREM2)
      LB4   = NTDL * NDSM * NBREM2
      CALL READRE(NTYTA,CHAR4(NZB(14)),IAB4,LB4,M,I)
      NZB(15)  = IAB4
      NZB(16)  = LB4
C     INITIALISER LA MATRICE ET LE SECOND MEMBRE
C     -------------------------------------------
c
c     forces de dirac?
c
      call trouve(it,'BDR'//numalp(nivtae),iabdir,long,NUMC,M)
      IF (NTYTA.EQ.2) THEN
        CALL AZEROR(LMUA5,1,1,M(IAMUA5))
        CALL AZEROR(1,1,LB4,M(IAB4))
      ELSE
        CALL AZEROD(LMUA5/NBREM2,1,1,M(IAMUA5))
        if (iabdir .eq. 0) then
            CALL AZEROD(1,1,LB4/NBREM2,M(IAB4))
        else
            call dcopy(LB4/NBREM2,m(iabdir),1,M(IAB4),1)
        endif
      ENDIF
C
C     TABLEAUX DE TRAVAIL
C     -------------------
      CALL READRE(1,':NDT',IANDT,NTYELM*NNOMAX,M,NRET)
      CALL READRE(1,':NDL',IANDLI,NNOMAX+1,M,NRET)
      CALL READRE(1,':L',IAL,NNOMAX,M,NRET)
      CALL READRE(1,':NOD',IANODL,LVECT*NDLMAX*NNOMAX,M,NRET)
      CALL READRE(1,':ADR',IALIG,LVECT*3,M,NRET)
      IACOL  = IALIG + LVECT
      IACOEF = IACOL + LVECT
C
C     LECTURE DES TYPES D'ELTS ET REORGANISATION DES NBRES 
C     DE DL / NOEUDS / TYPE
C
      III = 0
      IANDLY = IATAE3 + NTYELM
      DO 7 II=1,NTYELM
         NNOETY = M(IATAE3+II-1)
         DO 13 IJ=1,NNOETY
            III = III + 1
            M(IANDT+(II-1)*NNOMAX+IJ-1) = M(IANDLY+III-1)
 13      CONTINUE
         DO 5 IJ=NNOETY+1,NNOMAX
            M(IANDT+(II-1)*NNOMAX+IJ-1) = 0
 5       CONTINUE 
 7    CONTINUE
C
C     INITIALISER LE TABLEAU ETRE
C     ---------------------------
      DO  15 I=1,4
          M(IAETRE+I-1) = 0
          IF(IEMILI .NE. 0) THEN
             IF(M(IAMILI+3+I) .NE. 0) M(IAETRE+I-1) = 1
          END IF
          M(IAETRE+3+I) = 0
          IF (IEFORC .NE. 0) THEN
             IF(M(IAFORC+3+I) .NE. 0) M(IAETRE+I+3) = 1
          END IF
   15 CONTINUE
      IF(IMPRE .LT. 0) WRITE (IMPRIM,300) (I,M(IAETRE+I-1),I=1,8)
C
C     INITIALISER LE TABLEAU LCPT
C     ---------------------------
      DO 16 I=1,NTYELM
   16    M(IALCPT+I-1)=0
      IA  = NZMAIL(66)
      CALL THEAS1(M,NFMAIL,M(IA),IA-1,NCACAR,NFTAE,NCOPNP,
     +         NDIM,NE,M(IALOPT),LLOPT,M(IAETRE),M(IACOO4),IOPT,
     +         M(IANAR),MMFR,M(IAX),M(IAMAIC),M(IAMAIB),M(IAITA),
     +         M(IATAE6), M(IALOTA),NTYELM,NTYTA,NL,L1,L2,M(IALCPT),
     +         NPROV,NFPOBA,IEMILI,IEFORC,NTHELA,M(IADUDT),IDIREC,
     +         NZB0(1),NZB0(2),M(IAXNOD),LXNOD,NZFORC(2),NZMILI(2),
     +         NZTAE(2),NC,LVECT,NCOUL,M(IACOU),M(IATRAV),LTRAV,
     +         IAL,IANDLI,IANODL,IANDT,IALIG,IACOL,IACOEF,KI,
     +         IAMUA4,IAMUA5,LMUA5,NTDL,NCODSA,NZB(2),
     +         ONMASS,ONRAID,ONSECM,ENERGY,LOI,FORCE,MILIEU)
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ---------------------------
C     
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,M(ICMUAS),19,NCMUAS,ICMUAS,
     +              I)
      IF ( NFMUAS .GT. 0 ) THEN
         I = NTDL+1
         IF(NCODSA.EQ.0) I = 2
         LE = M(IAMUA4+I-1)*NBREM2
         WRITE(NFMUAS) LE,(M(IAMUA5-1+I),I = 1,LE)
      END IF  
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
      CALL SDSAUV(M,'B   ',NFB,NIB,NZB,16,NCB,ICB,I)
      IF ( NFB .GT. 0 )  THEN
         WRITE(NFB) LB4 ,(M(IAB4-1+I),I=1,LB4)
      END IF
C
      IF ( IABS(IMPRE) .GT. 2 ) THEN
         LB4 = 45+LB4+22*NTB
         WRITE (IMPRIM,160) LB4
      END IF 
C
C     TUER LES TABLEAUX DE TRAVAIL
C     ----------------------------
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
  100 FORMAT(1X,78('&')/' MODULE THEASS : ',20A4)                       #F
  300 FORMAT(8('  ETRE(',I1,') = ',I2))                                 #F
  500 FORMAT(' FIN DU MODULE THEASS '/1X,78('&')/)                      #F
  110 FORMAT(' %% ERREUR THEASS NE PAS PAS ETRE UTILISE POUR RESOUDRE ',#F
     1     /,'    DES PROBLEMES THERMO-ELASTIQUES')                     #F
  160 FORMAT(' NOMBRE DE MOTS EN MEMOIRE CENTRALE POUR LA SDS B :',I8,/)#F
C
C 100 FORMAT(1X,78('&')/' MODULE THEASS : ',20A4)                       #GB
C 300 FORMAT(8('  ETRE(',I1,') = ',I2))                                 #GB
C 500 FORMAT(' END OF MODULE THEASS '/1X,78('&')/)                      #GB
C110  FORMAT(' %% ERROR THEASS CANNOT BE USED FOR SOLVING ',            #GB
C    1       'THERMO-ELASTIC PROBLEMS  ')                               #GB
C 160 FORMAT(' NUMBER OF WORDS IN CENTRAL MEMORY FOR THE D.S. B :',I8,/)#GB
      END
