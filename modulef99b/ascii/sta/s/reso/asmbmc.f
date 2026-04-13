      SUBROUTINE ASMBMC(M,NOT,NDSM,NCODSB,NFTAE,NITAE,NFNDL1,NINDL1,
     +                  NFB,NIB,NTB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ASSEMBLAGE  DES SECONDS MEMBRES
C  ---    REELS  SIMPLE OU DOUBLE PRECISION COMPLEXE SIMPLE PRECISION
C         TOUS LES TABLEAUX RESIDENT SIMULTANEMENT EN M.C.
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
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS   NOVEMBRE 1979
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZB(16),NZTAE(22)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,NTAE5,IATAE5,LTAE5,
     +                   NTAE6,IATAE6,LTAE6
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
C
      EQUIVALENCE (NEB,NZB(1)) , (NETAE,NZTAE(1))
C
C     LE TITRE ET LES PARAMETRES D APPEL
C     ----------------------------------
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,99)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NOT,NDSM,NFTAE,NITAE,
     +                                     NFNDL1,NINDL1,NFB,NIB,NTB
C
C     RESTAURATION DE LA S.D.E. TAE
C     -----------------------------
      IF ( NFTAE .LE. 0 ) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,I,K)
      NE     = M(IATAE2)
      NOE1   = M(IATAE2+1) + 1
      NTACE  = M(IATAE2+2)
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
      NTYT   = M(I + 1)
      CALL TYPMOT(NTYT,NBREMO)
      NINDI  = M(I + 2)
      NCODE  = M(I + 3)
C
      IF ( NTYT.GE.5 .AND. LTAE6.LT.NMNST+2) THEN
         IATAE6 = 0
         LTAE6  = LTAE6 + 2
         CALL READRE(NTYT,CHAR4(NTAE6),IATAE6,LTAE6,M,I)
      END IF
      IF ( NINDI .NE. 2 ) THEN
         WRITE (IMPRIM,130) NINDI,NOT
         STOP
      END IF
C
      IF ( NCODE .GT. 0 ) THEN
         WRITE (IMPRIM,140) NOT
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
      LB3 = MAX(LB3,2)
      CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,I)
      M(IAB3)   = 0
      M(IAB3+1) = NTDL
C
      K   = NTDL * NDSM * NBREMO
      LB4 = MAX(LB4,K)
      CALL READRE(NTYT,CHAR4(NB4),IAB4,LB4,M,I)
C     INITIALISATION DU SECOND MEMBRE
      IF( IDIRAC .EQ. 1) THEN
         CALL TRTATA(M(IADIR),M(IAB4),LB4)
      ELSE
          IF(NTYT.EQ.2) THEN
            CALL AZEROR(1,1,LB4,M(IAB4))
          ELSE
            CALL AZEROD(1,1,LB4/2,M(IAB4))
          END IF
      END IF
C
C     ASSEMBLAGE DES SECONDS MEMBRES B(NDSM,NTDL) EN MC
C     --------------------------------------------------
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,180) NOT,NINDI,NCODE,NCODSB
      IF ( NTYT .EQ. 2 ) THEN
         CALL ASSEBR(M,NE,NOT,NFTAE,M(IATAE5),M(IATAE6),M(IATAE6),
     +               NTACE,NDSM,NTDL,M(IAB4),NETAE)
      ELSE IF (NTYT .EQ. 5 ) THEN
         CALL ASSEBD(M,NE,NOT,NFTAE,M(IATAE5),M(IATAE6 + 2),M(IATAE6),
     +               NTACE,NDSM,NTDL,M(IAB4),NETAE)
      ELSE
         WRITE (IMPRIM,150) NTYT
         STOP
      END IF
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
      CALL SDSAUV(M,'B   ',NFB,NIB,NZB,16,NCB,ICB,I)
      IF ( NFB .GT. 0 )  THEN
         WRITE(NFB) K ,(M(IAB4-1+I),I=1,K)
         NEB = NEB+1
      END IF
C
      IF ( IABS(IMPRE) .GT. 2 ) THEN
         K = 45+K+22*NTB
         WRITE (IMPRIM,160) K
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,170)
C
C  99 FORMAT(1X,' THE NEW VERSION OF THIS PROGRAM IS ASEMBV',           #GB
C    +       ' IT HAS THE SAME ARGUMENTS')                              #GB
C 100 FORMAT(1X,78('&')/' MODULE ASMBMC : ',20A4)                       #GB
C 110 FORMAT(' ARRAY TO ASSEMBLE               (NOT) : ',I6,/,          #GB
C    +       ' NUMBER OF LOAD CASES           (NDSM) : ',I6,/,          #GB
C    +       ' INPUT D.S. TAE      (NFTAE AND NITAE) : ',2I6,/,         #GB
C    +       ' INPUT D.S. NDL1   (NFNDL1 AND NINDL1) : ',2I6,/,         #GB
C    +       ' OUTPUT D.S. B           (NFB AND NIB) : ',2I6,/,         #GB
C    +       ' NUMBER OF ARRAYS ASSOCIATED     (NTB) : ',I6/)           #GB
C 120 FORMAT(/,' %% ERROR ASMBMC : NFTAE MUST BE POSITIVE '/)           #GB
C 130 FORMAT(/,' %% ERROR ASMBMC : NUMBER OF INDICES ',I6,              #GB
C    +         ' DOF ARRAY ',I6,'OF THE D.S. TAE ',/,                   #GB
C    +     20X,' THIS NUMBER OF INDICES MUST BE 2 '/)                   #GB
C 140 FORMAT(/,' %% ERROR ASMBMC : THE ARRAY',I5,' OF THE D.S. TAE IS   #GB
C    +MSYMMETRIC' ,/,20X,' NOT POSSIBLE'/)                              #GB
C 150 FORMAT(/' %% ERROR ASMBMC : TYPE OF B ',I6,/,                     #GB
C    +       20X,' ASSEMBLY NOT PROGRAMMED'/)                           #GB
C 180 FORMAT(' ASSEMBLY OF THE ELEMENT ARRAY ',I4,' HAS ',I4,           #GB
C    +' INDEX(CES), OF STORAGE CODE ',I4,//,                            #GB
C    +' STORAGE CODE OF THE GLOBAL RHS VECTOR ',I6/)                    #GB
C 160 FORMAT(' NUMBER OF WORDS IN CENTRAL MEMORY FOR THE OUTPUT',       #GB
C    + 'D.S. B :',I8,/)                                                 #GB
C 170 FORMAT(' FEND OF MODULE ASMBMC '/1X,78('&'))                      #GB
C
   99 FORMAT(' LA NOUVELLE VERSION DE CE PROGRAMME EST ASEMBV',         #F
     +       ' AVEC LES MEMES PARAMETRES')                              #F
  100 FORMAT(1X,78('&')/' MODULE ASMBMC : ',20A4)                       #F
  110 FORMAT(' TABLEAU A ASSEMBLER       (NOT) : ',I6,/,                #F
     +       ' NOMBRE DE CAS DE CHARGE  (NDSM) : ',I6,/,                #F
     +       ' S.D.E TAE    (NFTAE  ET NITAE ) : ',2I6,/,               #F
     +       ' S.D.E NDL1   (NFNDL1 ET NINDL1) : ',2I6,/,               #F
     +       ' S.D.S B      (NFB    ET NIB   ) : ',2I6,/,               #F
     +       ' NOMBRE DE TABLEAU ASSOCIE (NTB) : ',I6/)                 #F
  120 FORMAT(/,' %% ERREUR ASMBMC : NFTAE DOIT ETRE POSITIF '/)         #F
  130 FORMAT(/,' %% ERREUR ASMBMC : NOMBRE D''INDICES ',I6,             #F
     +         ' DU TABLEAU ',I6,' DE LA SD TAE ',/,                    #F
     +     20X,' CE NOMBRE D''INDICES DOIT ETRE 2 '/)                   #F
  140 FORMAT(/,' %% ERREUR ASMBMC : LE TABLEAU',I5,' DE LA SD TAE EST SY#F
     +METRIQUE' ,/,20X,' IMPOSSIBILITE'/)                               #F
  150 FORMAT(/' %% ERREUR ASMBMC : TYPE DE B ',I6,/,                    #F
     +       20X,' ASSEMBLAGE NON PROGRAMME'/)                          #F
  180 FORMAT(' ASSEMBLAGE DU TABLEAU ELEMENTAIRE ',I4,' A ',I4,         #F
     +' INDICE(S),DE CODE DE STOCKAGE ',I4,//,                          #F
     +' CODE DE STOCKAGE DU SECOND MEMBRE GLOBAL ',I6/)                 #F
  160 FORMAT(' NOMBRE DE MOTS EN MEMOIRE CENTRALE POUR LA SDS B :',I8,/)#F
  170 FORMAT(' FIN DU MODULE ASMBMC '/1X,78('&'))                       #F
C
      END
