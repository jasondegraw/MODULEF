      SUBROUTINE THENEW(M,XM,DM,NFMAIL ,NIVMAI,NFCOOR,NIVCOO,IEMILI,
     +                  NFMILI,NIVMIL,IEFORC,NFFORC,NIVFOR,NFTAE,NIVTAE,
     +                  NTTAE,IOPT,NL,L1,L2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NIB0,NFNDL1,NINDL1,LVECT,NOMCOU,
     +                  ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES DIFFERENTS  TABLEAUX ELEMENTAIRES ( MASSE RIGIDITE
C  ---   SECONDS MEMBRES CONTRAINTES ) DANS LA RESOLUTION D'UN PROBLEME
C        DE THERMIQUE OU D'ELASTICITE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    M,XM,DM    : SUPER TABLEAU DE TRAVAIL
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
C                 4 ELASTICITE AVEC PERTES 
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
C    LVECT      : LONGUEUR DES VECTEURS
C    NOMCOU     : NOM DU TABLEAU DES COULEURS
C    ON...      : SOUS-PROGRAMME DE CALCUL DES TABLEAUX ELEMENTAIRES
C    FORCE,MILIEU
C               : SOUS-PROGRAMMES DECRIVANT LES DONNEES
C ......................................................................
C     PROGRAMMEUR : MARINA VIDRASCU  ** INRIA **  1993
C                    P. PATE                      1993
C ......................................................................
      PARAMETER (LDIREC = 8)
      CHARACTER*4 CHAR4,NOMCOU,KINFO*80,NTITR*80
      DOUBLE PRECISION L1,L2
      DIMENSION M(*),XM(*),DM(*),L1(NL),L2(NL),IOPT(*),
     +        NZMAIL(67),NZTAE(22),NZCOOR(16),NZMILI(34),NZFORC(34)
     +        ,NZB(16)
      INTEGER DIRECT(LDIREC)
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
C        CALCUL DE L'OPTION (ISO,ANISO....)  EST FAIT DANS THEINI
C
C         NDSD = M(IAMAI3+3)
C        IF (NDIM .EQ. 3) THEN
C            IAMI = NZMILI(12)
C         ELSE
C            IAMI = NZMILI(15)
C         END IF
C         IO = 1000
C         DO 10 NDS = 1,NDSD
C            IO1 = M(IAMI+7*(NDS-1)+3)
C            IF (IO1 .EQ. -21) IO1 = -1
C            IO  = MIN(IO,IO1)
C 10      CONTINUE
C         IF (IOPT(1) .NE. 0) IOPT(1)= IO
CC         IF (IOPT(2) .NE. 0) IOPT(2)= IO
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
         CALL SDREST(M,'B   ',NFB0,NIB0,NZB,16,NCB,ICB)
         IAB4 = NZB(15)
         IF(NFB0.GT.0) READ(NFB0) LE,(M(IAB4+I-1),I=1,LE)
C
      ENDIF
C
C    LES EXTERNAL LOI ET ENERGY NE SONT PAS UTILISES ICI. A METTRE????
C
      CALL THEINI(M,NFMAIL,NIVMAI,NZMAIL,NZCOOR,IEMILI,NZMILI,
     +                  IEFORC,NZFORC,NDSM,NFTAE,NIVTAE,NZTAE,
     +                  NTTAE,IOPT,NL,L1,L2,NNTAE,NPROV,NFPOBA,
     +                  NTHELA,NFB0,NZB,NFNDL1,NINDL1,LVECT,NC,
     +                  NCOUL,ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU,
     +                  ENERGY,LOI,THENE1,LXBNL,DIRECT,LDIREC,
     +                  NOMCOU,IACOU,IANAR,MMFR,IATRAV,LTRAV,IALOPT,
     +                  LLOPT,IAX,IAITA,IALCPT,IADUDT,IAETRE,IALOTA,
     +                  IAXNOD,LXNOD)
      IATAE4 = NZTAE(15)
      IATAE6 = NZTAE(21)
      NTYTA  = M(IATAE4+1)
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
      CALL THENE2(M,M(IA),NFMAIL,NOPFI,NCACAR,NFTAE,NCOPNP,
     +         NDIM,NE,M(IALOPT),LLOPT,M(IAETRE),M(IACOO4),IOPT,
     +         M(IANAR),MMFR,M(IAX),M(IAMAIC),M(IAMAIB),M(IAITA),
     +         M(IATAE6), M(IALOTA),NTYELM,NTYTA,NL,L1,L2,M(IALCPT),
     +         NPROV,NFPOBA,IEMILI,IEFORC,NTHELA,M(IADUDT),DIRECT,
     +         NZB(1),NZB(2),M(IAXNOD),LXNOD,NZFORC(2),NZMILI(2),
     +         NZTAE(2),NZMAIL(2),NC,LVECT,NCOUL,M(IACOU),M(IATRAV),
     +         LTRAV, ONMASS,ONRAID,ONSECM,ONCNTR,FORCE,MILIEU)
C
C    FERMER LE FICHIER NFPOBA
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
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,500)
C
  100 FORMAT(1X,78('&')/' MODULE THENEW : ',20A4)                       #F
  300 FORMAT(8('  ETRE(',I1,') = ',I2))                                 #F
  500 FORMAT(' FIN DU MODULE THENEW '/1X,78('&')/)                      #F
C
C 100 FORMAT(1X,78('&')/' MODULE THENEW : ',20A4)                       #GB
C 300 FORMAT(8('  ETRE(',I1,') = ',I2))                                 #GB
C 500 FORMAT(' END OF MODULE THENEW '/1X,78('&')/)                      #GB
C
      END
