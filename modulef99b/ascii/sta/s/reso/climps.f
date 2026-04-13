      SUBROUTINE CLIMPS(M,NIVO,VTG,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFB,NIB,NFBDCL,NIBDCL,NFMUAS,NIMUAS,NFBS,NIBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :
C   -----
C   PRISE  EN COMPTE DES CONDITIONS AUX LIMITES
C   STOCKAGE DU PROFIL OU SKY-LINE
C   1 TYPE DE CONDITIONS AUX LIMITES
C   U              =   V
C    NOEUD , DL
C
C   LES TABLEAUX RESIDENT SUR MEMOIRE SECONDAIRE A ACCES DIRECT
C
C   PARAMETRES D ENTREE:
C   --------------------
C   M     : TABLEAU DE TRAVAIL DE LM MOTS
C   NIVO  :0 =>CONDITIONS AUX LIMITES SUR A SEULEMENT
C              ET BLOCAGE  A(IA)=VTG
C          1 =>CONDITIONS AUX LIMITES SUR B SEULEMENT
C              ET BLOCAGE  B(IB)=VTG*V
C          2 =>CONDITIONS AUX LIMITES SUR A ET B
C              ET BLOCAGE  A(IA)=A(IA)*VTG , B(IB)=A(IA)*VTG*V
C          3 =>CONDITIONS AUX LIMITES SUR A ET B PAR TRANSFERT DE
C              A(I,J)*V DANS B(J) PUIS A(I,I)=VTG I NO DU D.L BLOQUE
C                               A(I,J)=0.  POUR I DIFFERENT DE J
C                               B(I)=V*VTG
C          4 =>CONDITIONS AUX LIMITES SUR A SEULEMENT
C                               A(I,I)=VTG
C                               A(I,J)=0. POUR J DIFFERENT DE I
C                              B N'EST PAS EMPLOYE
C   VTG   : VALEUR DE MULTIPLICATION DES COEFFICIENTS DIAGONAUX DES D.L
C           BLOQUES
C   NFNDL1: FICHIER DU TABLEAU NDL1  SI NFNDL1  EST NON NUL (>=0)
C   NINDL1: NIVEAU DE LA S.D.E NDL1
C   NFMUA : INDICATEUR DE SUPPORT DE LA S.D MUA EN ENTREE (<0)
C   NIMUA : NIVEAU DE LA S.D.E MUA
C   NFB   : INDICATEUR DE SUPPORT DE LA S.D B   EN ENTREE (<0)
C   NIB   : NIVEAU DELA S.D.E B
C   NFBDCL: INDICATEUR DE SUPPORT DE LA S.D.E. BDCL (>=0)
C   NIBDCL: NIVEAU DE LA S.D.E BDCL
C   NFMUAS: INDICATEUR DE SUPPORT DE LA S.D.S. MUA (<0)
C   NIMUAS: NIVEAU DE LA S.D.S MUA
C   NFBS  : INDICATEUR DE SUPPORT DE LA S.D.S. B (<0)
C   NIBS  : NIVEAU DE LA S.D.S B
C   ATTENTION : SI NFB NON EGAL NFBS ALORS LE NBRE DE MOTS DE LEURS PAGE
C               DOIT ETRE EGAL
C               IDEM SI NFMUA NON EGAL NFMUAS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR: A.PERRONNET LAN189 PARIS   NOVEMBRE 1979
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      DIMENSION NZMUA(19),NZB(16),NZBDCL(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(29),IMPRE,IFILL(3)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB ,IAB,LB
      COMMON/ALBDCL/NEBDCL,NBCL0,IABCL0,LBCL0,NBCL1,IABCL1,LBCL1,
     +                     NBCL2,IABCL2,LBCL2,NBCL3,IABCL3,LBCL3,
     +                     NBCL4,IABCL4,LBCL4,NBCL5,IABCL5,LBCL5,
     +                     NBCL6,IABCL6,LBCL6
      EQUIVALENCE (NZMUA(1),NEMUA),(NZB(1),NEB),(NZBDCL(1),NEBDCL)
C
C     IMPRESSION ET TESTS SUR LES NO DE FICHIERS
C     ------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I = 1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NIVO,VTG,NFNDL1,NINDL1,
     +    NFMUA,NIMUA,NFB,NIB,NFBDCL,NIBDCL,NFMUAS,NIMUAS,NFBS,NIBS
C
      IF (NFMUA.LT.0 .AND. NFMUAS.LT.0 .AND. NFB.LT.0 .AND. NFBS.LT.0
     +    .AND. ( NIVO .EQ. 2 .OR. NIVO .EQ. 3 )) GO TO 1
      IF (NFMUA.LT.0 .AND. NFMUAS.LT.0 .AND. ( NIVO.EQ.0 .OR. NIVO.EQ.4)
     +)  GO TO 1
      IF ( NFB.LT.0 .AND. NFBS.LT.0 .AND. NIVO.EQ.1 ) GO TO 1
         WRITE (IMPRIM,120) NFMUA,NFMUAS,NFB,NFBS
         STOP
    1 CONTINUE
C
C     INITIALISATIONS
C     ---------------
C      NCODSA = 0   OPTIM
C      NCODSB = 0   OPTIM
      NDSM   = 0
      IPROT = 0
C
C     ADRESSAGE DE LA S.D.E.MUA
C     ---------------------------
      PRINT*, ' ADRESSAGE DE LA S.D.E.MUA'
      IF(NIVO.EQ.1) GOTO 91
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
C
      IF ( NIMUA .NE. NIMUAS ) THEN
      CALL COPISD(M,'MUA ',5,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,ICMUAS)
      CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
      ELSE
         M(IAMUA0+30) = M(IAMUA0+30)+1
         NCMUAS = NCMUA
         ICMUAS = ICMUA
      END IF
C
      NOE1   = M(IAMUA2+9)
C      NCODSA = M(IAMUA2+5)    OPTIM
C      LBDP   = M(IAMUA2+6)    OPTIM
      LBDPDL = M(IAMUA2+7)
      ND     = M(IAMUA2+8)
      NTY    = M(IAMUA2)
      CALL TYPMOT(NTY,NBREMO)
      NBLOCA = M(IAMUA2+1)
C
C     ADRESSAGE DE LA S.D.E. B
C     ------------------------
      PRINT*, 'ADRESSAGE DE LA S.D.E. B'
   91 IF(NIVO.EQ.0 .OR. NIVO.EQ.4) GOTO 17
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,ICB)
C
      IF(NIB.EQ.NIBS) GOTO 4
      CALL COPISD(M,'B   ',4,NIB,NCB,ICB,NIBS,NCBS,ICBS)
      CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      GOTO 6
C
    4 M(IAB0+30) = M(IAB0+30)+1
      NCBS = NCB
      ICBS = ICB
C
    6 NDSM = M(IAB2+2)
      NTY = M(IAB2)
      NBLOCB = M(IAB2+5)
      CALL TYPMOT(NTY,NBREMO)
      NOE1= M(IAB2+6)
      ND = M(IAB2+8)
C      NCODSB = M(IAB2+10)    OPTIM
C
C     ADRESSAGE DE LA S.D.E. NDL1
C     --------------------------
   17 NOE1 = NOE1 + 1
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
      PRINT*, ' ADRESSAGE DE LA S.D.E. NDL1'
C
C     ADRESSAGE DE LA S.D.E. BDCL
C     ---------------------------
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +LE,I)
      NCLRL = M(IABCL2+2) 
      PRINT*,' ADRESSAGE DE LA S.D.E. BDCL '
C
C     LES S.D.S B ET MUA SONT EN ACCES DIRECT
C     ---------------------------------------
      IF ( NCLRL .NE. 0 ) THEN
         WRITE (IMPRIM,150)
         STOP
      END IF
C
C     SAUVEGARDE DES PREMIERS TABLEAUX DE LA S.D.S. MUA
C     -------------------------------------------------
      PRINT*, 'SAUVEGARDE DES PREMIERS TABLEAUX DE LA S.D.S. MUA'
      IF(NIVO.EQ.1) GOTO 40
      NFMUAD = IABS(NFMUAS)
      CALL OUVDIR(NFMUAD,NBPAGA,LPAGE ,I,IPROT,M)
      LA = LPAGE
      CALL READRE(NTY,CHAR4(NA),IAA,LA,M,I)
      M(IAMUA2+11) = 1
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,NZMUA,19,NCMUAS,ICMUAS,
     +I)
      IF(NFMUAS.EQ.NFMUA) GOTO 40
C
C     COPIE DE NFMUA SUR NFMUAS
C     -------------------------
      PRINT*, '  COPIE DE NFMUA SUR NFMUAS'
      CALL OUVDIR(-NFMUA,NBPAGA,LPAGEA,I,IPROT,M)
      IF ( LPAGE .NE. LPAGEA ) THEN
         WRITE (IMPRIM,160) LPAGEA,LPAGE
         STOP
      END IF
      DO 41 I = 1,NBLOCA
         CALL LECDIR(-NFMUA,NEMUA+I,M(IAA))
         CALL ECRDIR(NFMUAD,NEMUA+I,M(IAA))
   41 CONTINUE
C
C     SAUVEGARDE DES PREMIERS TABLEAUX DE LA S.D.S. B
C     -----------------------------------------------
   40 IF(NIVO.EQ.0 .OR. NIVO.EQ.4) GOTO 48
      PRINT*,  'SAUVEGARDE DES PREMIERS TABLEAUX DE LA S.D.S. B'
      NFBD = IABS(NFBS)
      CALL OUVDIR(NFBD,NBPAGA,LPAGE ,I,IPROT,M)
      LB = LPAGE
      CALL READRE(NTY,CHAR4(NB),IAB,LB,M,I)
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF(NFBS.EQ.NFB) GOTO 48
C
C     COPIE DE LA S.D.E. B DANS LA S.D.S. B
C     -------------------------------------
      PRINT*, ' COPIE DE LA S.D.E. B DANS LA S.D.S. B'
      CALL OUVDIR(-NFB,NBPAGA,LPAGEB,I,IPROT,M)
      IF ( LPAGE .NE. LPAGEB ) THEN
         WRITE (IMPRIM,170) LPAGEB,LPAGE
         STOP
      END IF
      DO 71 I = 1,NBLOCB
         CALL LECDIR(-NFB,NEB+I,M(IAB))
         CALL ECRDIR(NFBD,NEB+I,M(IAB))
   71 CONTINUE
C
C     LA PRISE EN COMPTE DE U(NOEUD,DL)  =  V
C     -------------------------------------
   48 PRINT*, 'LA PRISE EN COMPTE DE U(NOEUD,DL)  =  V'
      CALL CLBDLS(M,NFBDCL,M(IABCL2),M(IABCL3),M(IABCL4),M(IABCL4),
     +NBLOCA,NFMUAD,M(IAMUA3),M(IAMU),M(IAA),
     +NBLOCB,NFBD,M(IAB3),M(IAB),IMPRE,IABCL4,VTG,NDSM,NIVO,NTDL,
     +LBDPDL)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,140)
C
C 100 FORMAT(1X,78('&')/' MODULE CLIMPS : ',20A4)                       #GB
C 110 FORMAT(' PROCESSING OPTION            (NIVO) : ',I6,/,            #GB
C    +       ' PENALTY VALUE                 (VTG) : ',G15.7,/,         #GB
C    +       ' INPUT D.S. NDL1 (NFNDL1 ET NINDL1 ) : ',2I6,/,           #GB
C    +       ' INPUT D.S. MUA  (NFMUAE ET NIMUAE ) : ',2I6,/,           #GB
C    +       ' INPUT D.S. B    (NFBE   ET NIBE   ) : ',2I6,/,           #GB
C    +       ' INPUT D.S. BDCL (NFBDCL ET NIBDCL ) : ',2I6,/,           #GB
C    +       ' OUTPUT D.S. MUA (NFMUAS ET NIMUAS ) : ',2I6,/,           #GB
C    +       ' OUTPUT D.S. B   (NFBS   ET NIBS   ) : ',2I6,/)           #GB
C 120 FORMAT(/' %% ERROR CLIMPS : NFMUA ',I6,' NFMUAS ',I6,             #GB
C    +' NFB ',I6,' NFBS ',I6,/,                                         #GB
C    +20X,' AL THESE VALUES MUST BE NEGATIVE         '/)                #GB
C 130 FORMAT(/' %% ERROR CLIMPS : THE NUMBER OF BLOCKS OF THE D.S. MUA  #GB
C    + MUST BE EQUAL TO 1'/)                                            #GB
C 140 FORMAT(' END OF MODULE CLIMPS ',/,1X,78('&'))                     #GB
C 150 FORMAT(/' %% ERROR CLIMPS : NCLRL MUST BE NUL '/)                 #GB
C 160 FORMAT(/' %% ERROR CLIMPS : LPAGE OF MUAE : ',I6/                 #GB
C    + '  LPAGE OF MUAS : ',I6/                                         #GB
C    + '  THESE NUMBERS OF WORDS PER PAGE MUST BE EQUAL '/)             #GB
C 170 FORMAT(/' %% ERROR CLIMPS : LPAGE OF BE : ',I6/                   #GB
C    + '  LPAGE OF BS : ',I6/                                           #GB
C    + '  THESE NUMBERS OF WORDS PER PAGE MUST BE EQUAL '/)             #GB
C
  100 FORMAT(1X,78('&')/' MODULE CLIMPS : ',20A4)                       #F
  110 FORMAT(' OPTION DE TRAITEMENT     (NIVO) : ',I6,/,                #F
     +       ' VALEUR DE PENALISATION    (VTG) : ',G15.7,/,             #F
     +       ' S.D.E. NDL1 (NFNDL1 ET NINDL1 ) : ',2I6,/,               #F
     +       ' S.D.E. MUA  (NFMUAE ET NIMUAE ) : ',2I6,/,               #F
     +       ' S.D.E. B    (NFBE   ET NIBE   ) : ',2I6,/,               #F
     +       ' S.D.E. BDCL (NFBDCL ET NIBDCL ) : ',2I6,/,               #F
     +       ' S.D.S. MUA  (NFMUAS ET NIMUAS ) : ',2I6,/,               #F
     +       ' S.D.S. B    (NFBS   ET NIBS   ) : ',2I6,/)               #F
  120 FORMAT(/' %% ERREUR CLIMPS : NFMUA ',I6,' NFMUAS ',I6,            #F
     +' NFB ',I6,' NFBS ',I6,/,                                         #F
     +20X,' TOUTES CES VALEURS DOIVENT ETRE NEGATIVES '/)               #F
  130 FORMAT(/' %% ERREUR CLIMPS : LE NOMBRE DE BLOC DE LA S.D.E. MUA DO#F
     +IT ETRE  1'/)                                                     #F
  140 FORMAT(' FIN DU MODULE CLIMPS ',/,1X,78('&'))                     #F
  150 FORMAT(/' %% ERREUR CLIMPS : NCLRL DOIT ETRE NUL '/)              #F
  160 FORMAT(/' %% ERREUR CLIMPS : LPAGE DE MUAE : ',I6/                #F
     + '  LPAGE DE MUAS : ',I6/                                         #F
     + '  CES NOMBRES DE MOTS PAR PAGE DOIVENT ETRE EGAUX '/)           #F
  170 FORMAT(/' %% ERREUR CLIMPS : LPAGE DE BE : ',I6/                  #F
     + '  LPAGE DE BS : ',I6/                                           #F
     + '  CES NOMBRES DE MOTS PAR PAGE DOIVENT ETRE EGAUX '/)           #F
C
      END
