       SUBROUTINE MUA2PC(M,ALFA1D,NFMUA1,NIMUA1,ALFA2D,NFMUA2,NIMUA2,
     +                   NFMUAS,NIMUAS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FORMER LA S.D.S MUA COMBINAISON LINEAIRE DES S.D.E. MUA1 ET 2
C  ---   MUAS = ALFA1D * MUA1 + ALFA2D * MUA2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C  M     : SUPER-TABLEAU DE TRAVAIL
C  ALFA1D: COEFFICIENT REEL DOUBLE PRECISION POUR MUA1
C  NF(NI)MUA* : FICHIER ET NIVEAU DES S.D.E. MUA1 ( NF >= 0)
C  ALFA2D: COEFFICIENT REEL DOUBLE PRECISION POUR MUA2
C  NF(NI)MUAS : IDEM POUR LA S.D.S. MUA
C  ATTENTION :
C  --- SI NIMUA1=NIMUAS LE PROFIL DE MUA1 DOIT CONTENIR CELUI DE MUA2
C      SI NIMUA2=NIMUAS LE PROFIL DE MUA2 DOIT CONTENIR CELUI DE MUA1
C SI NIMUA1=NIMUA2 ALORS OBLIGATOIREMENT NFMUA1 DOIT ETRE EGAL A NFMUA2
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS  ET IRIA OCTOBRE 1979
C  .....................................................................
      CHARACTER*4 CHAR4
      DOUBLE PRECISION ALFA1D,ALFA2D
      DIMENSION M(*),KMUA(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDAT(9),IMPRE,IFILL(3)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      EQUIVALENCE (KMUA(1),NEMUA)
  100 FORMAT(1X,78('&')/' MODULE MUA2PC : ',20A4/1X,78('&'))
  200 FORMAT(1X,78('&')/' FIN DU MODULE MUA2PC '/1X,78('&'))
  101 FORMAT(/' ALFA1D : ',G20.12,' NFMUA1 : ',I6,' NIMUA1 : ',I6/
     +        ' ALFA2D : ',G20.12,' NFMUA2 : ',I6,' NIMUA2 : ',I6/
     +        ' S.D.S MUA  ( NFMUAS ET NIMUAS ) : ',2I6)
  110 FORMAT(' %% ERREUR MUA2PC : UN DES 3 FICHIERS NFMUA EST DIRECT')
  120 FORMAT(' %% ERREUR MUA2PC : NIMUA1 = NIMUA2'/
     +       '    MAIS NFMUA1 NON EGAL A NFMUA2 ',2I6)
  130 FORMAT(/' %% ERREUR MUA2PC : LES CARACTERISTIQUES SUIVANTES
     + DE LA MATRICE ET DES VECTEURS DOIVENT ETRE IDENTIQUES :'/
     +'    TYPE (NTY) : ',2I5/
     +'    NOMBRE DE D.L PAR NOEUDS (ND) : ',2I5/
     +'    NOMBRE DE NOEUDS (NOE) : ',2I7/
     +'    ORDRE DE LA MATRICE ET DES VECTEURS (NTDL) : ',2I8)
  140 FORMAT(' %% ERREUR MUA2PC : NPROF1 : ',I6,' PROFIL A1 : ',I9/
     +       '                    NPROF2 : ',I6,' PROFIL A2 : ',I9/
     +       '    CES PROFILS DOIVENT ETRE IDENTIQUES SI NIMUA1',
     +       ' OU NIMUA2 = NIMUAS')
C
C     IMPRESSION DU TITRE
C     -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,101) ALFA1D,NFMUA1,NIMUA1,
     +                         ALFA2D,NFMUA2,NIMUA2,NFMUAS,NIMUAS
C
C     ETUDE DE COMPATIBILITE
C     ----------------------
      IF(NFMUA1 .GE. 0  .AND.  NFMUA2 .GE. 0  .AND. NFMUAS .GE. 0)
     +  GOTO 1
      WRITE (IMPRIM,110)
      STOP
C
C     RESTAURATION DE LA S.D.E. MUA1
C     ------------------------------
    1 CALL SDREST(M,'MUA ',NFMUA1,NIMUA1,KMUA,19,            NCMUA1,
     +            ICMUA1)
      IF(NFMUA1.GT.0) READ(NFMUA1) LE,(M(IAA-1+I),I=1,LE)
      NTY1   = M(IAMUA2   )
      NPROF1 = M(IAMUA2+ 5)
      LBDPD1 = M(IAMUA2+ 7)
      ND1    = M(IAMUA2+ 8)
      NOE1   = M(IAMUA2+ 9)
      NTDL1  = M(IAMUA2+10)
      IMU1   = IAMU
      IA1    = IAA
C
C     RESTAURATION DE LA S.D.E. MUA2
C     ------------------------------
      IF(NIMUA1 .EQ. NIMUA2 .AND. NFMUA1 .EQ. NFMUA2) GOTO 2
      IF ( NIMUA1 .EQ. NIMUA2 ) THEN
         WRITE (IMPRIM,120) NFMUA1,NFMUA2
         STOP
      END IF
C
      CALL SDREST(M,'MUA ',NFMUA2,NIMUA2,KMUA,19,            NCMUA2,
     +            ICMUA2)
      IF(NFMUA2.GT.0) READ(NFMUA2) LE,(M(IAA-1+I),I = 1,LE)
    2 NTY    = M(IAMUA2   )
      NPROF2 = M(IAMUA2+ 5)
      LBDPD2 = M(IAMUA2+ 7)
      ND     = M(IAMUA2+ 8)
      NOE    = M(IAMUA2+ 9)
      NTDL   = M(IAMUA2+10)
      IMU2   = IAMU
      IA2    = IAA
C
C     ETUDE DE COMPATIBILITE
C     ----------------------
      IF(NTY.EQ.NTY1
     +.AND. ND.EQ.ND1 .AND. NOE.EQ.NOE1 .AND. NTDL.EQ.NTDL1)  GOTO 3
      WRITE (IMPRIM,130) NTY,NTY1,ND,ND1,NOE,NOE1,NTDL,NTDL1
      STOP
C
    3 CALL TYPMOT(NTY,NBREMO)
      INIV = -1
      IF(NIMUA1 .EQ. NIMUAS) INIV = 0
      IF(NIMUA2 .EQ. NIMUAS) INIV = 1
      IF(INIV) 4,5,6
C
C     GENERATION DE LA S.D.S. MUAS
C     ----------------------------
    4 CALL COPISD(M,'MUA ',4,NIMUA1,NCMUA1,ICMUA1,NIMUAS,NCMUAS,ICMUAS)
      GOTO 7
C
    5 NCMUAS = NCMUA1
      ICMUAS = ICMUA1
C      IMUS   = IMU1    OPTIM
      IAS    = IA1
      GOTO 7
C
    6 NCMUAS = NCMUA2
      ICMUAS = ICMUA2
C      IMUS   = IMU2    OPTIM
      IAS    = IA2
C
    7 CALL INICSD(M,'MUA ',NIMUAS,KMUA,19,NCMUAS,ICMUAS)
C
C     RECHERCHE DU TYPE DE PROFIL DE MUA1 ET MUA2
C     -------------------------------------------
      NP1 = 0
      NP2 = 0
      LBDPDL = MAX0(LBDPD1,LBDPD2)
      NTDL1  = NTDL + 1
      MEMEPR = 0
      IF(NPROF1 .NE. 0 .AND. NPROF2 .NE. 0) GOTO 11
      IF(NPROF1 .NE. 0) GOTO 10
C
C     A1 EST DIAGONALE
C     ----------------
      IMUS   = IMU2
      NPROFS = NPROF2
      IF(NPROF2 .NE. 0) GOTO 8
C
C     A1 ET A2 SONT DIAGONALES
C     -----------------------
      NPROFS = 0
      LMU    = 2
      CALL READRE(1,CHAR4(NMU),IAMU,LMU,M,I)
      M(IAMU  ) = 0
      M(IAMU+1) = NTDL
      LA = NTDL * NBREMO
      M(IAMUA2+3) = LA
      CALL READRE(NTY,CHAR4(NA),IAA,LA,M,I)
      MEMEPR = 1
      IAS    = IAA
      GOTO 29
C
C     A1 DIAGONALE A2 NON DIAGONALE
C     ----------------------------
    8 LMU = NTDL1
      CALL READRE(1,CHAR4(NMU),IAMU,LMU,M,I)
      M(IAMU) = 0
      DO 9 I=1,NTDL
         M(IAMU+I) = M(IMUS+I)
    9 CONTINUE
      LA = M(IAMU+NTDL) * NBREMO
      CALL READRE(NTY,CHAR4(NA),IAA,LA,M,I)
      IAS = IAA
      GOTO 29
C
C     A1 NON DIAGONALE A2 DIAGONALE
C     ----------------------------
   10 IMUS   = IMU1
      NPROFS = NPROF1
      GOTO 8
C
C     A1 ET A2 NON DIAGONALES
C     -----------------------
   11 IF(M(IMU1+NTDL) .NE. M(IMU2+NTDL) .OR. NPROF1 .NE. NPROF2) GOTO 13
      DO 12 I=1,NTDL
         IF(M(IMU1+I) .NE. M(IMU2+I)) GOTO 13
   12 CONTINUE
      MEMEPR = 1
      NPROFS = NPROF1
      IMUS   = IMU1
      GOTO 8
C
C     A1 ET A2 N ONT PAS MEME PROFIL.RECHERCHE DU PROFIL MAXIMUM
C     ---------------------------------------------------------
   13 IMUS = 0
      CALL READRE(1,':MUS',IMUS,NTDL1,M,I)
      M(IMUS) = 0
      MU1I = 0
      MU2I = 0
      NMN = -1
      IF(NPROF1 .EQ. 1  .AND.  NPROF2 .EQ.-1) NMN = 0
      IF(NPROF1 .EQ.-1  .AND.  NPROF2 .EQ. 1) NMN = 1
      DO 18 I=1,NTDL
         MU1I1 = M(IMU1 + I)
         MU2I1 = M(IMU2 + I)
         N1    = MU1I1 - MU1I
         N2    = MU2I1 - MU2I
         IF ( NMN .EQ. 0 ) THEN
            N1 = 2 * N1 - 1
         ELSE IF ( NMN .GT. 0 ) THEN
            N2 = 2 * N2 - 1
         END IF
         IF ( N1-N2) 14,15,16
   14       NP2 = 1
   15       N   = N2
            GOTO 17
C
   16       NP1 = 1
            N   = N1
C
   17    M(IMUS+I) = M(IMUS-1+I) + N
         IF(LBDPDL .LT. N) LBDPDL = N
         MU1I = MU1I1
         MU2I = MU2I1
   18 CONTINUE
      IF(INIV) 19,20,22
C
C     NIVEAUX DIFFERENTS DECLARATION DE MU ET A DE MUAS
C     ------------------------------------------------
   19 CALL RENOMM(':MUS',CHAR4(NMU),IAMU,LMU,M)
      LA      = NBREMO * M(IMUS+NTDL)
      CALL READRE(NTY,CHAR4(NA),IAA,LA,M,I)
      IAS     = IAA
      GOTO 23
C
C     NIVEAUX NIMUAS = NIMUA1
C     -----------------------
   20 IF(NP2 .EQ. 1) GOTO 21
      CALL INICSD(M,'MUA ',NIMUAS,KMUA,19,NCMUA1,ICMUA1)
      IMUS    = IAMU
      IAS     = IAA
      GOTO 23
C
C     PROFILS DIFFERENTS SANS INCLUSION DE L UN DANS L AUTRE
C     ------------------------------------------------------
   21 WRITE (IMPRIM,140) NPROF1,M(IMU1+NTDL),NPROF2,M(IMU2+NTDL)
      STOP
C
C     NIMUA2 = NIMUAS
C     --------------
   22 IF(NP1 .EQ. 1) GOTO 21
C
C     MISE A JOUR DU TABLEAU MUA2 DE LA S.D.S. MUAS
C     ---------------------------------------------
   23 IF(NPROF1 * NPROF2) 24,25,27
   24 NPROFS = -1
      GOTO 28
C
   25 IF(NPROF1) 26,27,26
   26 NPROFS = NPROF1
      GOTO 28
C
   27 NPROFS = NPROF2
   28 M(IAMUA2+3) = M(IMUS+NTDL) * NBREMO
C
   29 M(IAMUA2+5) = NPROFS
      M(IAMUA2+6) = LBDPDL
      M(IAMUA2+7) = LBDPDL
      M(IAMUA2+4) = 1
C
C     APPEL DE L ALGORITHME
C     ---------------------
      IF(NTY .LT. 5) THEN
         CALL MUA2PR(NTDL,MEMEPR,ALFA1D,NPROF1,M(IMU1),M(IA1),
     +               ALFA2D,NPROF2,M(IMU2),M(IA2),M(IMUS),M(IAS))
      ELSE
         CALL MUA2PD(NTDL,MEMEPR,ALFA1D,NPROF1,M(IMU1),M(IA1),
     +               ALFA2D,NPROF2,M(IMU2),M(IA2),M(IMUS),M(IAS))
      END IF
C
C     SAUVEGARDE DE LA S.D.S. MUA
C     ----------------------------
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,KMUA,19,NCMUAS,ICMUAS,
     +                    I)
      LE = M(IAMUA2+3)
      IF(NFMUAS .GT. 0) WRITE(NFMUAS) LE,(M(IAA-1+I),I=1,LE)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
      END
