      SUBROUTINE ASEMBV(M,NOT,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +                  NFB,NIB,NTB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  ASSEMBLAGE  VECTORIEL DES SECONDS MEMBRES
C  ---    REELS  SIMPLE OU DOUBLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M     : SUPER TABLEAU DE TRAVAIL
C  NOT   : NUMERO DU TABLEAU A ASSEMBLER PARMI CEUX DES ELEMENTS
C  NDSM  : NOMBRE DE SECONDS MEMBRES
C  NCODSB: NUMERO CODE DE STOCKAGE DE B TOUJOURS NON SYMETRIQUE
C  NF(NI)TAE  : FICHIER SUPPORT ET NIVEAU DE LA SDE TAE
C  NF(NI)NDL1 : FICHIER SUPPORT ET NIVEAU DE LA SDE NDL1
C  NF(NI)B    : FICHIER SUPPORT ET NIVEAU DE LA SDS B
C  NTB        : NOMBRE DE TABLEAUX ASSOCIES A LA SDS A LIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C  ...................................................................
      CHARACTER*4 CHAR4,NOMCOU,NUMALP*1,KINFO*80,TITRE0*80
      DIMENSION M(*),NZB(16),NZTAE(22),IN(4,4)
C
C     LE TITRE ET LES PARAMETRES D APPEL
C     ----------------------------------
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      TITRE0  = KINFO('TITRE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) TITRE0
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NOT,NDSM,NFTAE,NITAE,
     +                                     NFNDL1,NINDL1,NFB,NIB,NTB
C
C     RESTAURATION DE LA S.D.E. TAE
C     -----------------------------
      IF ( NFTAE .LE. 0 ) THEN
         WRITE (IMPRIM,120)
         CALL ARRET(120) 
      END IF
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
      IATAE0 = M(ICTAE+2)
      IATAE1 = M(ICTAE+5)
      IATAE2 = M(ICTAE+8)
      IATAE3 = M(ICTAE+11)
      IATAE4 = M(ICTAE+14)
      IATAE5 = M(ICTAE+17)
      IATAE6 = M(ICTAE+20)
C
      NTTAE  = M(IATAE0+31)
      NIV    = M(IATAE0+29)
      NE     = M(IATAE2)
      NOE1   = M(IATAE2+1) + 1
      NTACE  = M(IATAE2+2)
      IF (M(IATAE2+9) .LT. 0) THEN
         LVECT = -M(IATAE2+9)
         KI    = 3
      ELSE
         LVECT = 1
         KI    = 2
      END IF
      NNOMAX = M(IATAE2+3)/LVECT
      ND     = M(IATAE2+4)
      NDLMAX = M(IATAE2+5)
      NDLEL  = NDLMAX*NNOMAX
C
C     VERIFIER :
C     -----------
C                1) SI LE MAILLAGE A ETE COLORIE
C                2) SI IL Y A DES FORCES DE DIRAC
C
C     NCOUL = 0 : LE TABLEAU DES COULEURS N'EXISTE PAS DANS TAE
C                 LES PAQUETS SONT TOUS DE LONGUEUR LVECT , SAUF
C                 PEUT-ETRE LE DERNIER
C     NCOUL = 1 : LE MAILLAGE EST COLORIE ; RECHERCHE DANS TAE
C                 DE COU,TABLEAU DES COULEURS
C
      IDIRAC = 0
      NCOUL  = 0
      IF (IATAE1 .NE. 0) THEN
         NOMCOU = 'TA'//NUMALP(NIV)//'7'
         DO 1 I = 0,NTTAE-1
            IF (M(IATAE1+I*22).EQ.ICHAR4(NOMCOU)) THEN
               IACOU  = M(IATAE1+I*22+1)
               LCOU   = M(IATAE1+I*22+2)
               NC     = LCOU-1
               NCOUL  = 1
            ELSE IF (M(IATAE1+I*22).EQ.ICHAR4('BDIR')) THEN
               IDIRAC = 1
               IADIR  = M(IATAE1+22*I+1)
            END IF
 1       CONTINUE
      END IF
      IF (NCOUL .EQ. 0) THEN
         NC    = NE/LVECT
         NREST = MOD(NE,LVECT)
         IF (NREST.NE.0) NC = NC+1
      END IF
C
C     INITIALISATION DE LA S.D.E NDL1
C     -------------------------------
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     ADRESSAGE DE TAE6 SECONDS MEMBRES ELEMENTAIRES
C     ----------------------------------------------
      I      = IATAE4 + 4 * NOT - 4
C      NMNST  = M(I    )    OPTIM
      NTYT   = M(I + 1)
      CALL TYPMOT(NTYT,NBREMO)
      NINDI  = M(I + 2)
      NCODE  = M(I + 3)
C
      IF ( NINDI .LT. 2 ) THEN
         WRITE (IMPRIM,130) NINDI,NOT
         CALL ARRET(130) 
      END IF
C
      IF ( NCODE .GT. 0 ) THEN
         WRITE (IMPRIM,140) NOT
         CALL ARRET(140) 
      END IF
C
C     ADRESSAGE DE LA S.D.S B
C     -----------------------
      CALL INICSD(M,'B   ',NIB,NZB,16,NCB,ICB)
      NZB(4) = 32
      CALL READRE(1,CHAR4(NZB(2)),NZB(3),NZB(4),M,I)
      CALL INTAB0('B   ',NIB,NTB,M(NZB(3)))
      IF ( NTB .GT. 0 ) CALL COTASD(M,NTB,NTB,NZB(5),NZB(6),NZB(7))
C
      NZB(10) = 11
      CALL READRE(1,CHAR4(NZB(8)),IAB2,NZB(10),M,I)
      NZB(9)    = IAB2
      M(IAB2)   = NTYT
      M(IAB2+1) = 2
      M(IAB2+2) = NDSM
      M(IAB2+3) = NTDL
      M(IAB2+4) = 1
      M(IAB2+5) = 1
      M(IAB2+6) = NOE1-1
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
      LB4   = NTDL * NDSM * NBREMO
      CALL READRE(NTYT,CHAR4(NZB(14)),IAB4,LB4,M,I)
      NZB(15)  = IAB4
      NZB(16)  = LB4
C     INITIALISATION DU SECOND MEMBRE
      IF( IDIRAC .EQ. 1) THEN
         CALL TRTATA(M(IADIR),M(IAB4),LB4)
      ELSE
          IF(NTYT.EQ.2) THEN
            CALL AZEROR(1,1,LB4,M(IAB4))
          ELSE IF (NTYT.EQ.5) THEN
            CALL AZEROD(1,1,LB4/2,M(IAB4))
          ELSE
            WRITE(IMPRIM,150) NTYT
            CALL ARRET(150)
          END IF
      END IF
C
C     LECTURE DES TYPES D'ELTS ET REORGANISATION DES NBRES 
C     DE DL / NOEUDS / TYPE
C
      NTYELM = M(IATAE2 + 6)
      CALL READRE(1,':NDT',IANDT,NTYELM*NNOMAX,M,NRET)
      III = 0
      IANDLY = IATAE3 + NTYELM
      DO 7 II=1,NTYELM
         NNOETY = M(IATAE3+II-1)
         DO 3 IJ=1,NNOETY
            III = III + 1
            M(IANDT+(II-1)*NNOMAX+IJ-1) = M(IANDLY+III-1)
 3       CONTINUE
         DO 5 IJ=NNOETY+1,NNOMAX
            M(IANDT+(II-1)*NNOMAX+IJ-1) = 0
 5       CONTINUE 
 7    CONTINUE
C
C     TABLEAUX DE TRAVAIL
C     -------------------
      CALL READRE(1,':NDL',IANDLI,NNOMAX+1,M,NRET)
      CALL READRE(1,':L',IAL,NNOMAX,M,NRET)
      CALL READRE(1,':NOD',IANODL,LVECT*NDLEL,M,NRET)
C
C  ======================================
C  === BOUCLE SUR LES ENREGISTREMENTS ===
C  ======================================
C
      DO 10 II=1,NC
C
C        LECTURE DES NOEUDS.
C        --------------------
C        CALCUL DE NDLEL:NOMBRE DE DEGRES DE LIBERTE DE CHAQUE
C        ELEMENT DU BLOC
C
         READ (NFTAE)LE,NTYE,NNO,(M(IATAE5+I-1),I=1,LE-2)
C
C        SAUT DES TABLEAUX INUTILES
C        ----------------------------
         DO 2 I=1,NOT-1
               READ(NFTAE)
  2      CONTINUE
C
C        LECTURE DES SECONDS MEMBRES ELEMENTAIRES TAE6
C        ---------------------------------------------
         NINDI1 = M(IATAE4+4*NOT-2)
         READ(NFTAE) LE1,(IN(NOT,I),I=1,NINDI1),
     &               (M(IATAE6+I-1),I=1,LE1-NINDI1)
C
         IF (NCOUL .EQ. 0) THEN
            LSUP = LVECT
            IF (II .EQ. NC .AND. NREST .NE. 0) LSUP = MIN(NREST,LVECT)
         ELSE
             LSUP = M(IACOU+II)- M(IACOU+II-1)
         END IF
C
C        APPEL DE L'ALGORITHME
C        -----------------------
         IF (ND .EQ. 1) THEN
            IADELI = IATAE5
            NDLEL  = NNO
         ELSE
            IANDTX = IANDT + (NTYE-1)*NNOMAX
            NDLEL  = 0
C
C           TOUS LES ELEMENTS D'UN PAQUET ONT LES MEMES CARACTERISTIQUES
C
            DO 13 I=1,NNO
C               NDLEL = NDLEL+NDL(M(IATAE5+I-1)+1)-NDL(M(IATAE5+I-1))
               NDLEL = NDLEL + M(IANDTX+I-1)
 13         CONTINUE
            CALL NOEUDS(LSUP,IN(NOT,2),NNO,NDLEL,M(IATAE5),M(IAL),
     &                 M(IANDLI),M(IANODL),NNOMAX,M(IANDTX))
            IADELI = IANODL
         END IF
C
C        -------------------------------------
C        --- SECONDS MEMBRES ELEMENTAIRES  ---
C        -------------------------------------
C
         IF (NTYT .EQ. 2) THEN
            CALL ASSMBR(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  NDSM,M(IAB4),NTDL)
         ELSE IF (NTYT .EQ. 5) THEN
            CALL ASSMBD(M(IADELI),NDLEL,LVECT,LSUP,M(IATAE6),IN(NOT,KI),
     +                  NDSM,M(IAB4),NTDL)
         ELSE
            WRITE (IMPRIM,150) NTYT
            CALL ARRET(150) 
         END IF
C
         DO 4 I=NOT+1,NTACE
            READ(NFTAE)
   4     CONTINUE
   10 CONTINUE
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
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,170)
C
C 100 FORMAT(1X,78('&')/' MODULE ASEMBV : ',20A4)                       #GB
C 110 FORMAT(' ARRAY TO ASSEMBLE              (NOT) : ',I6,/,           #GB
C    +       ' NUMBER OF LOAD CASES          (NDSM) : ',I6,/,           #GB
C    +       ' INPUT D.S. TAE     (NFTAE AND NITAE) : ',2I6,/,          #GB
C    +       ' INPUT D.S. NDL1  (NFNDL1 AND NINDL1) : ',2I6,/,          #GB
C    +       ' OUTPUT D.S. B          (NFB AND NIB) : ',2I6,/,          #GB
C    +       ' NUMBER OF ASSOCIATED TABLES    (NTB) : ',I6/)            #GB
C 120 FORMAT(/,' %% ERROR ASEMBV : NFTAE MUST BE POSITIVE '/)           #GB
C 130 FORMAT(/,' %% ERROR ASEMBV : NUMBER OF INDEX(CES) ',I6,           #GB
C    +         ' OF ARRAY ',I6,' OF THE D.S. TAE ',/,                   #GB
C    +     20X,' THIS NUMBER OF INDEX MUST BE >=2 '/)                   #GB
C 140 FORMAT(/,' %% ERROR ASEMBV : THE ARRAY',I5,' OF THE D.S. TAE IS   #GB
C    +SYMMETRIC' ,/,20X,' NOT POSSIBLE'/)                               #GB
C 150 FORMAT(/' %% ERROR ASEMBV : TYPE OF B ',I6,/,                     #GB
C    +       20X,' ASSEMBLY NOT PROGRAMMED'/)                           #GB
C 160 FORMAT(' NUMBER OF WORDS IN CENTRAL MEMORY FOR THE D.S. B :',I8,/)#GB
C 170 FORMAT(' END OF MODULE ASEMBV '/1X,78('&'))                       #GB
C
  100 FORMAT(1X,78('&')/' MODULE ASEMBV : ',20A4)                       #F
  110 FORMAT(' TABLEAU A ASSEMBLER       (NOT) : ',I6,/,                #F
     +       ' NOMBRE DE CAS DE CHARGE  (NDSM) : ',I6,/,                #F
     +       ' S.D.E TAE    (NFTAE  ET NITAE ) : ',2I6,/,               #F
     +       ' S.D.E NDL1   (NFNDL1 ET NINDL1) : ',2I6,/,               #F
     +       ' S.D.S B      (NFB    ET NIB   ) : ',2I6,/,               #F
     +       ' NOMBRE DE TABLEAU ASSOCIES (NTB) : ',I6/)                #F
  120 FORMAT(/,' %% ERREUR ASEMBV : NFTAE DOIT ETRE POSITIF '/)         #F
  130 FORMAT(/,' %% ERREUR ASEMBV : NOMBRE D''INDICES ',I6,             #F
     +         ' DU TABLEAU ',I6,' DE LA SD TAE ',/,                    #F
     +     20X,' CE NOMBRE D''INDICES DOIT ETRE >=2 '/)                 #F
  140 FORMAT(/,' %% ERREUR ASEMBV : LE TABLEAU',I5,' DE LA SD TAE EST SY#F
     +METRIQUE' ,/,20X,' IMPOSSIBILITE'/)                               #F
  150 FORMAT(/' %% ERREUR ASEMBV : TYPE DE B ',I6,/,                    #F
     +       20X,' ASSEMBLAGE NON PROGRAMME'/)                          #F
  160 FORMAT(' NOMBRE DE MOTS EN MEMOIRE CENTRALE POUR LA SDS B :',I8,/)#F
  170 FORMAT(' FIN DU MODULE ASEMBV '/1X,78('&'))                       #F
C
      END
