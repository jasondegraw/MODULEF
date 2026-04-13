      SUBROUTINE ASMBMS(M,NOT,NDSM,NCODBB,NFTAE,NITAE,NFNDL1,NINDL1,
     +                  NFB,NIB,NTB)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ASSEMBLAGE  DES SECONDS MEMBRES
C -----             REELS  SIMPLE OU DOUBLE PRECISION
C                   COMPLEXE SIMPLE PRECISION
C       LA S.D.S. B RESIDE SUR MEMOIRE SECONDAIRE A ACCES DIRECT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C --------------------
C   M     : SUPER TABLEAU DE TRAVAIL
C   NOT   : NO DU TABLEAU A ASSEMBLER PARMI CEUX ATTACHES AUX ELEMENTS
C   NDSM  : NBRE DE SECONDS MEMBRES
C   NCODBB: NO CODE DE STOCKAGE DE B TOUJOURS NON SYMETRIQUE
C Z         CETTE VALEUR EST ACTUELLEMENT FORCEE A -1 DANS NCODSB
C   NFTAE : NO DU FICHIER SUPPORT DES TABLEAUX A ASSEMBLER (>0)
C   NITAE : NIVEAU DE LA S.D TAE
C   NFNDL1: INDICATEUR DE SUPPORT DE LA S.D NDL1 (>=0)
C   NINDL1: NIVEAU DE LA S.D NDL1
C   NFB   : INDICATEUR DE SUPPORT DE LA S.D B (<0)
C   NIB   : NIVEAU DE LA S.D.S B
C   NTB   : NBRE DE TABLEAUX ASSOCIES A LA S.D A LIRE SUR DES CARTES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS   NOVEMBRE 1979
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZB(16),NZTAE(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,NTAE5,IATAE5,LTAE5,
     +                   NTAE6,IATAE6,LTAE6
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE (NEB,NZB(1)) , (NETAE,NZTAE(1))
C
C     LE TITRE ET LES PARAMETRES D APPEL
C     ----------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 1 ) WRITE (IMPRIM,110) NOT,NDSM,NFTAE,NITAE,
     +                                     NFNDL1,NINDL1,NFB,NIB,NTB
C
C     RESTAURATION DE LA S.D.E. TAE
C     --------------------
      IF ( NFTAE .LE. 0 ) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
C
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,I,LE)
      NE     = M(IATAE2)
      NOE1   = M(IATAE2+1) + 1
      NTACE  = M(IATAE2+2)
      NNOMAX = M(IATAE2+3)
      ND     = M(IATAE2+4)
      IDIRAC = 0
      NNTAE  = M(IATAE0+31)
      IF ( NNTAE .NE. 0) THEN
         DO 1 I = NNTAE,1,-1
            IF( CHAR4(M(IATAE1+22*I-22)) .EQ. 'BDIR') THEN
              IDIRAC = 1
              IADIR  = M(IATAE1+22*I-21)
              GO TO 2
            END IF
    1    CONTINUE
      END IF
C
C     INITIALISATION DE LA S.D.E NDL1
C     -------------------------------
    2 NTDL=LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     ADRESSAGE DE TAE6 SECONDS MEMBRES ELEMENTAIRES
C     ----------------------------------------------
      I      = IATAE4 + 4 * NOT - 4
      NMNST  = M(I    )
      NTYB   = M(I + 1)
      CALL TYPMOT(NTYB,NBREMO)
      NINDI  = M(I + 2)
      NCODE  = M(I + 3)
C
      IF(NTYB.LT.5 .OR. LTAE6.GE.NMNST+2) GOTO 67
      IATAE6 = 0
      LTAE6  = LTAE6 + 2
      CALL READRE(NTYB,CHAR4(NTAE6),IATAE6,LTAE6,M,I)
C
   67 IF ( NINDI .NE. 2  ) THEN
         WRITE (IMPRIM,130) NINDI,NOT,NFTAE
         STOP
      END IF
C
      IF ( NCODE .GT. 0 ) THEN
         WRITE (IMPRIM,140) NOT,NFTAE,NCODE
         STOP
      END IF
C
C     ADRESSAGE DE LA S.D.S B
C     -----------------------
      CALL INICSD(M,'B   ',NIB,NZB,16,NCB,ICB)
      LB0 = MAX(LB0,32)
      CALL READRE(1,CHAR4(NB0),IAB0,LB0,M,I)
      CALL INTAB0('B   ',NIB,NTB,M(IAB0))
      IF ( NTB .GT. 0 ) CALL COTASD(M,NTB,NTB,NB1,IAB1,LB1)
C
      LB2 = MAX(LB2,11)
      CALL READRE(1,CHAR4(NB2),IAB2,LB2,M,I)
C
C     INITIALISATIONS DES PREMIERS TABLEAUX DE LA S.D.S. B
C     ----------------------------------------------------
      NFBD   = -NFB
      IPROT  = 0
      CALL OUVDIR(NFBD,NBPAGE,LPAGE,I,IPROT,M)
      I      = NDSM*NBREMO
      NLPARP = MIN(LPAGE/I,NTDL)
      NBLOC  = NTDL/NLPARP
      IF (NTDL-NBLOC*NLPARP .NE. 0) NBLOC = NBLOC+1
      M(IAB2)= NTYB
      M(IAB2+1) = 2
      M(IAB2+2) = NDSM
      M(IAB2+3) = NLPARP
      M(IAB2+4) = 1
      M(IAB2+5) = NBLOC
      M(IAB2+6) = NOE1-1
      M(IAB2+7) = 1
      M(IAB2+8) = ND
      M(IAB2+9) = NTDL
      M(IAB2+10)= -1
C
      LB3 = MAX(LB3,NBLOC+1)
      CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,I)
      M(IAB3)   = 0
      DO 63 I=1,NBLOC
        M(IAB3+I) = I * NLPARP
   63 CONTINUE
      M(IAB3+NBLOC) = NTDL
      LB4 = MAX(LB4,LPAGE)
      CALL READRE(NTYB,CHAR4(NB4),IAB4,LB4,M,I)
C
C     SAUVEGARDE DES PREMIERS TABLEAUX DE B
C     -------------------------------------
      CALL SDSAUV(M,'B   ',NFB,NIB,NZB,16,NCB,ICB,I)
C
C     ADRESSAGE DES TABLEAUX AUXILIAIRES
C     ----------------------------------
      IAMP   =  0
      CALL READRE(1,':PPP',IAMP,NNOMAX,M,I)
      IADLPN =  0
      CALL READRE(1,':DLP',IADLPN,NNOMAX+1,M,I)
C
C     ADRESSAGE DE LA MEMOIRE PAGINEE
C     ---------------------------------
      NBMAPA = NBLOC
      NUMPAG = 2
      CALL INITMP(M,NUMPAG,NBMAPA,LPAGE,NTYB,CHAR4(NB4),
     +            IAB4,IMPRE,N,IANPAG)
C
C     ASSEMBLAGE EFFECTIF
C     -------------------
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,180) NOT,NINDI,NCODE,NCODBB
      IF ( NTYB .EQ. 2 ) THEN
C
C     MISE A ZERO DES NBLOC PAGES
C
      IF (IDIRAC .EQ. 0) THEN
        IB = M(IANPAG+NBMAPA)
        CALL AZEROR(1,1,LPAGE,M(IB))
      ELSE
         IB = IADIR
      END IF
      DO 8 I=1,NBLOC
           CALL ECRDIR(NFB,NEB+I,M(IB))
           IF (IDIRAC .EQ. 1) IB = IB +LPAGE
    8 CONTINUE
      CALL ASSBPR(M,M,NE,NOT,NFTAE,NETAE,NTACE,M(IATAE5),M(IAMP),
     +  M(IADLPN),M(IATAE6),NDSM,NTDL,NFBD,NEB,LPAGE,NBLOC,M(IAB3),
     +  N,M(IANPAG+2*NBMAPA),M(IANPAG+NBMAPA))
      ELSE IF (NTYB .EQ. 5 ) THEN
C
C     MISE A ZERO DES NBLOC PAGES
C
      IF (IDIRAC .EQ. 0) THEN
        IB = M(IANPAG+NBMAPA)
        LPAGE2 = LPAGE/2
        CALL AZEROD(1,1,LPAGE2,M(IB))
      ELSE
         IB = IADIR
      END IF
      DO 7 I=1,NBLOC
           CALL ECRDIR(NFB,NEB+I,M(IB))
           IF (IDIRAC .EQ. 1) IB =IB +LPAGE
    7 CONTINUE
C
      CALL ASSBPD(M,M,NE,NOT,NFTAE,NETAE,NTACE,M(IATAE5),M(IAMP),
     +  M(IADLPN),M(IATAE6+2),M(IATAE6),NDSM,NTDL,NFBD,NEB,LPAGE,NBLOC,
     +  M(IAB3),N,M(IANPAG+2*NBMAPA),M(IANPAG+NBMAPA))
      ELSE
C
         WRITE (IMPRIM,150) NTYB,NFB
         STOP
      END IF
C
C     DESTRUCTION DES TABLEAUX AUXILIAIRES
C     ------------------------------------
  115 CALL TUER(':PPP',M)
      CALL TUER(':DLP',M)
      IF (N.LE.1) GOTO 65
      N = N-1
      DO 66 I = 1,N
         CALL TUER(CHAR4(M(IANPAG+I)),M)
   66 CONTINUE
C
   65 NUMPAG = INCANO(':MPZ',NUMPAG,3)
      CALL TUER(CHAR4(NUMPAG),M)
C
C     FERMETURE DU FICHIER
C     --------------------
      NEB   = NEB+NBLOC
C
      IF(IABS(IMPRE).LE.2) GOTO 60
      I = LB0 + LB1 + LB2 + LB3 + LB4
      WRITE (IMPRIM,160) I
   60 CONTINUE
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,170)
C
C
C 100 FORMAT(1X,78('&')/' MODULE ASMBMS : ',20A4)                       #GB
C 110 FORMAT(' ARRAY TO ASSEMBLER            (NOT) : ',I6,/,            #GB
C    +       ' NUMBER OF LOAD CASES         (NDSM) : ',I6,/,            #GB
C    +       ' I.D.S TAE        (NFTAE  ET NITAE ) : ',2I6,/,           #GB
C    +       ' I.D.S NDL1       (NFNDL1 ET NINDL1) : ',2I6,/,           #GB
C    +       ' O.D.S B          (NFB    ET NIB   ) : ',2I6,/,           #GB
C    +       ' NUMBER OF ASSOCIATED TABLES (NTB)   : ',I6/)             #GB
C 120 FORMAT(/,' %% ERROR ASMBMS : NFTAE MUST BE POSITIF '/)            #GB
C 130 FORMAT(/,' %% ERROR ASMBMS : NUMBER OF INDEX(CES) ',I6,           #GB
C    +         ' OF ARRAY ',I6,'OF THE D.S. TAE ',/,                    #GB
C    +     20X,' THIS NUMBER OF INDEXM UST BE EQUAL TO 2 '/)            #GB
C 140 FORMAT(/,' %% ERROR ASMBMS : THE ARRAY',I5,' OF THE D.S. TAE IS SY#GB
C    +MMETRIC' ,/,20X,' NOT POSSIBLE')                                  #GB
C 150 FORMAT(/' %% ERROR ASMBMS : TYPE OF B ',I6,/,                     #GB
C    +       20X,' ASSEMBLY NOT PROGRAMMED'/)                           #GB
C 180 FORMAT(' ASSEMBLY OF ELEMENT ARRAY ',I4,' HAS ',I4,' INDEX(CES)',/#GB
C    + ,' WITH STORAGE CODE ',I4,//,                                    #GB
C    +  ' STORAGE CODE OF RIGHT HAND SIDE ',I6/)                        #GB
C 160 FORMAT(' NUMBER OF WORDS IN CENTRAL MEMORY FOR THE D.S. B :',I8,/)#GB
C 170 FORMAT(' END OF MODULE ASMBMS '/1X,78('&'))                       #GB
C
  100 FORMAT(1X,78('&')/' MODULE ASMBMS : ',20A4)                       #F
  110 FORMAT(' TABLEAU A ASSEMBLER       (NOT) : ',I6,/,                #F
     +       ' NOMBRE DE CAS DE CHARGE  (NDSM) : ',I6,/,                #F
     +       ' S.D.E TAE    (NFTAE  ET NITAE ) : ',2I6,/,               #F
     +       ' S.D.E NDL1   (NFNDL1 ET NINDL1) : ',2I6,/,               #F
     +       ' S.D.S B      (NFB    ET NIB   ) : ',2I6,/,               #F
     +       ' NOMBRE DE TABLEAU ASSOCIE (NTB) : ',I6/)                 #F
  120 FORMAT(/,' %% ERROR ASMBMS : NFTAE DOIT ETRE POSITIF '/)          #F
  130 FORMAT(/,' %% ERREUR ASMBMS : NOMBRE D''INDICES ',I6,             #F
     +         ' DU TABLEAU ',I6,' DE LA SD TAE ',/,                    #F
     +     20X,' CE NOMBRE D''INDICES DOIT ETRE 2 '/)                   #F
  140 FORMAT(/,' %% ERREUR ASMBMS : LE TABLEAU',I5,' DE LA SD TAE EST SY#F
     +METRIQUE' ,/,20X,' IMPOSSIBILITE'/)                               #F
  150 FORMAT(/' %% ERREUR ASMBMS : TYPE DE B ',I6,/,                    #F
     +       20X,' ASSEMBLAGE NON PROGRAMME'/)                          #F
  180 FORMAT(' ASSEMBLAGE DU TABLEAU ELEMENTAIRE ',I4,' A ',I4,         #F
     +' INDICE(S)',/,' DE CODE DE STOCKAGE ',I4,//,                     #F
     +               ' CODE DE STOCKAGE DU SECOND MEMBRE ',I6/)         #F
  160 FORMAT(' NOMBRE DE MOTS EN MEMOIRE CENTRALE POUR LA SDS B :',I8,/)#F
  170 FORMAT(' FIN DU MODULE ASMBMS '/1X,78('&'))                       #F
C
      END
