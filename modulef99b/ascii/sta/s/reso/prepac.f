      SUBROUTINE PREPAC(M,NNOMAX,ND,NDSM,NCLRL,NCODSA,NTY,NFMAIL,NIMAIL,
     +                  NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUA,NIMUA,NTMUA,
     +                  LBDP,LBDPDL,MCNDL1,MCMUA,MCB)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  MODULE PREPAC : CREATION DE LA SD MUA ( SAUF MUA5 )
C  -------------   MATRICE PROFIL SYMETRIQUE OU NON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M      : SUPER TABLEAU DE TRAVAIL
C  NNOMAX : NOMBRE MAX DE NOEUDS PARMI TOUS LES TYPES D'ELEMENTS
C  ND     : NOMBRE DE DEGRE DE LIBERTE EN CHAQUE NOEUD S IL EST CONSTANT
C           = 0  SINON
C  NDSM   : NOMBRE DE SECONDS MEMBRES
C  NCLRL  : NOMBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C  NCODSA : CODE DE STOCKAGE DU PROFIL
C           > 0  STOCKAGE DE LA SEULE PARTIE TRIANGULAIRE SUPERIEURE
C           = 0  STOCKAGE DE LA MATRICE SUPPOSEE DIAGONALE
C           < 0  STOCKAGE DU PROFIL COMPLET MATRICE NON SYMETRIQUE
C             1 EN VALEUR ABSOLUE POINTEUR MU SUR LES D.L
C  NTY    : TYPE DU TABLEAU MUA4 ET B4 A ASSEMBLER
C  NF(MAIL,NDL1,BDCL,MUA) : INDICATEUR DE SUPPORT DES S.D. MAIL,..
C  NI(MAIL,NDL1,BDCL,MUA) : NIVEAU DE CES S.D.
C  NTMUA  : NOMBRE DE TABLEAUX ASSOCIES A LA S.D.S MUA ET A LIRE SUR DES
C           CARTES-DONNEES
C  PARAMETRES DE SORTIE :
C  --------------------
C  LBDP   : PLUS GRANDE DIFFERENCE ENTRE 2 NOEUDS D UN MEME ELEMENT
C  LBDPDL : PLUS GRANDE DIFFERENCE ENTRE 2 D . L  D UN MEME ELEMENT
C  MCNDL1,MCMUA,MCB : NOMBRE DE MOTS DES TABLEAUX NDL1,MUA,B
C  AVERTISSEMENT :
C  -------------
C  CE MODULE SOUS-ENTEND QUE CONDL1 COMACO ET COBDCL SI NCLRL > 0
C  ONT ETE EXECUTES AUPARAVANT.
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : A.PERRONNET LAN189  PL.GEORGE
C                 JP.PELLE (LABORATOIRE DE MECANIQUE THEORIQUE)
C  .....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZMAIL(67),NZMUA(19),NZBDCL(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,
     +       NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +       NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +       NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +       NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +       NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +       NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +       NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +       NMAIL,IAMAIL,LMAIL
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMUA4,IAMUA4,LMUA4,NMUA5,IAMUA5,L5
      COMMON /ALBDCL/NEBDCL,NBCL0,IABCL0,LBCL0,NBCL1,IABCL1,LBCL1,
     +                      NBCL2,IABCL2,LBCL2,NBCL3,IABCL3,LBCL3,
     +                      NBCL4,IABCL4,LBCL4,NBCL5,IABCL5,LBCL5,
     +                      NBCL6,IABCL6,LBCL6
      EQUIVALENCE (NEMAIL,NZMAIL(1)),(NEMUA,NZMUA(1)),(NEBDCL,NZBDCL(1))
C
C    IMPRESSION DU TITRE
C    -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 2 ) WRITE(IMPRIM,105) ND,
     +                    NDSM,NCLRL,NCODSA,NTY,NFMAIL,NIMAIL,
     +                    NFNDL1,NINDL1,NFBDCL,NIBDCL,NFMUA,NIMUA,NTMUA
C
C    ADRESSAGE DE LA S.D. MAIL
C    -------------------------
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,
     +            NCMAIL,ICMAIL)
C
      IF ( NCODSA ) 1,3,2
    1 NCODST = -1
      GO TO 4
    2 NCODST =  1
      GO TO 4
    3 NCODST =  0
      IF ( NCLRL .EQ. 0 ) GO TO 4
      NCODST =  1
      WRITE (IMPRIM,110)
C
    4 NE   = M(IAMAI3      )
      NOE  = M(IAMAI3 + 1  )
      NOE1 = NOE + 1
C
C    ADRESSAGE DE LA S.D.E NDL1
C    --------------------------
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
      LMU1 = NTDL + 1
      IF ( NCODST .EQ. 0 ) LMU1 = 2
      IS   = 1
C
C    ADRESSAGE DU TABLEAU MUA4, POINTEUR DANS A
C    MUA4(I+1) = ADRESSE DU DERNIER COEFFICIENT DIAGONAL DU NOEUD I
C    --------------------------------------------------------------
      CALL INICSD(M,'MUA ',NIMUA,NZMUA,19,NCMUA,ICMUA)
      LMUA4  = MAX(LMUA4,LMU1)
      CALL READRE(1,CHAR4(NMUA4),IAMUA4,LMUA4,M,NRET)
      IAMUDL = IAMUA4
      IF ( NCODST .EQ. 0 ) GO TO 5
      IAMUA4 = IAMUA4 + NTDL + 1 - NOE1
C
C    ADRESSAGE EVENTUEL DE LA S.D.E BDCL
C    -----------------------------------
    5 IF ( NCLRL .GT. 0 ) THEN
         CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +               NCBDCL,ICBDCL)
      END IF
      IF ( NCODSA .EQ. 0 ) NCODST = 0
C
C    LE TABLEAU MUA4
C    ---------------
      CALL PREPA1(M,M,M,M,M,NCODST,IS,NTY,M(IAMUDL),M(IAMUA4),LBDP,
     +            LBDPDL,NFMAIL,NFBDCL,NNOMAX,NE,NOE,NDSM,NCLRL,NTDL)
      IAMUA4 = IAMUDL
C
C    ADRESSAGE DE LA S.D.S MUA
C    -------------------------
      CALL TYPMOT(NTY,NBREMO)
      LMUA0 = MAX(LMUA0,32)
      CALL READRE(1,CHAR4(NMUA0),IAMUA0,LMUA0,M,NRET)
C
C    INITIALISATION DU 1-ER TABLEAU DE LA S.D MUA
C    --------------------------------------------
      CALL INTAB0('MUA ',NIMUA,NTMUA,M(IAMUA0))
      IF ( NTMUA .GT. 0 ) CALL COTASD(M,NTMUA,NTMUA,NMUA1,IAMUA1,LMUA1)
C
C    LE TABLEAU MUA2
C    ---------------
      LMUA2 = MAX(LMUA2,12)
      CALL READRE(1,CHAR4(NMUA2),IAMUA2,LMUA2,M,NRET)
      M(IAMUA2)      = NTY
      NBLOC = 1
      M(IAMUA2 + 1 ) = 1
      M(IAMUA2 + 2 ) = NTDL
      LMUA5    = NTDL * NBREMO
      IF ( NCODST .NE. 0 ) LMUA5 = M(IAMUA4+NTDL) * NBREMO
      LAA   = LMUA5
      M(IAMUA2 + 3 ) = LMUA5
      M(IAMUA2 + 4 ) = 1
      M(IAMUA2 + 5 ) = NCODST
      M(IAMUA2 + 6 ) = LBDP
      M(IAMUA2 + 7 ) = LBDPDL
      M(IAMUA2 + 8 ) = ND
      M(IAMUA2 + 9 ) = NOE
      M(IAMUA2 + 10) = NTDL
      M(IAMUA2 + 11) = 0
C
C      NMA = 0     OPTIM
      IER = 0
      IF ( NFMUA .LT. 0 ) THEN
C
C        FICHIER EN ACCES DIRECT
C        -----------------------
         NFMUAD = -NFMUA
         IPROT  = 0
         CALL OUVDIR(NFMUAD,NBPAGE,LPAGE,IPLEC,IPROT,M)
         LMUA30 = MAX(LMUA3,NBPAGE)
         CALL READRE(1,CHAR4(NMUA3),IAMUA3,LMUA30,M,NRET)
C       DECOUPAGE EN PAGES DE TAILLE < LPAGE
         J     = 0
         NBLOC = 1
         NCOL  = 0
         M(IAMUA3) = 0
         IF ( NCODST .EQ. 0 ) THEN
C
C           MATRICE DIAGONALE
C           -----------------
            NBLOC = NTDL / LPAGE
            IF ( NTDL-NBLOC*LPAGE .GT. 0) NBLOC = NBLOC + 1
            NCOL  = LPAGE
            DO 8 I=1,NBLOC
               M(IAMUA3+I) = I * LPAGE
    8       CONTINUE
                             ELSE
C
C           MATRICE NON DIAGONALE
C           ---------------------
            DO 9 I = 1,NTDL
               J1 = (M(IAMUA4+I)-M(IAMUA4-1+I)) * NBREMO
               IF ( J1 .GT. LPAGE ) GO TO 91
               IF ( J+J1 .LE. LPAGE ) GO TO 16
               M(IAMUA3+NBLOC) = I - 1
               J = 0
               NCOL  = MAX(NCOL,I-1-M(IAMUA3-1+NBLOC))
               NBLOC = NBLOC + 1
               IF ( NBLOC .LT. NBPAGE ) GO TO 16
               WRITE (IMPRIM,120) NBPAGE,NFMUA
               CALL ARRET(120) 
   16          J = J + J1
    9       CONTINUE
            NCOL = MAX(NCOL,NTDL-M(IAMUA3-1+NBLOC))
          END IF
C
          M(IAMUA3+NBLOC) = NTDL
          M(IAMUA2 + 1 )  = NBLOC
          M(IAMUA2 + 2 )  = NCOL
          M(IAMUA2 + 3 )  = LPAGE
          LMUA5 = LPAGE
C
C         MISE A JOUR DE LA TAILLE DE MUA3
C         --------------------------------
          LMUA3 = MAX(LMUA3,NBLOC+1)
          CALL READRE(1,CHAR4(NMUA3),IAMUA3,LMUA3,M,NRET)
C          NMA   = LMUA30 - LMUA3     OPTIM
                          ELSE
C
C     FICHIER NFMUA EN ACCES SEQUENTIEL
C     ---------------------------------
         LMUA3 = MAX(LMUA3,2)
         CALL READRE(1,CHAR4(NMUA3) ,IAMUA3,LMUA3,M,NRET)
         M(IAMUA3)   = 0
         M(IAMUA3+1) = NTDL
      END IF
C
      NEMUA = 0
C
C    SAUVEGARDE DE LA S.D. MUA ( SANS A MATRICE NON ENCORE ASSEMBLEE)
C    ----------------------------------------------------------------
      CALL SDSAUV(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA,I)
      IF ( NFMUA .GE. 0 ) GO TO 83
      IF ( (NEMUA+NBLOC) .LE. NBPAGE ) GO TO 83
      I = NEMUA + NBLOC
      WRITE (IMPRIM,130) NFMUA,NBPAGE,LPAGE,I
      IER = 1
      GO TO 83
C
   91 WRITE (IMPRIM,140) NFMUA,LPAGE,J1
      IER = 1
C
C     IMPRESSION DES RESULTATS
C     ------------------------
   83 MCMUA  = 44+LMU1+LAA+22*NTMUA+LMUA3
      MCB    = 45+NDSM*NTDL*NBREMO
      MCNDL1 = 0
      IF ( ND .EQ. 0 ) MCNDL1 = NNPSEG + 1
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150) LAA,LBDP,LBDPDL,NNOMAX,
     +                    NDSM,MCNDL1,MCMUA,MCB
      IF ( IER .EQ. 1 ) THEN
         WRITE (IMPRIM,160)
         CALL ARRET(160) 
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,170)
C
C 100 FORMAT(1X,78('&')/' MODULE PREPAC : ',20A4)                       #GB
C 105 FORMAT(' NUMBER OF D.O.F. PER NODE          (ND) : ',I6,/,        #GB
C    +       ' NUMBER OF LOAD CASES             (NDSM) : ',I6,/,        #GB
C    +       ' PRESENCE OF LINEAR RELATIONS    (NCLRL) : ',I6,/,        #GB
C    +       ' MATRIX STORAGE CODE            (NCODSA) : ',I6,/,        #GB
C    +       ' TYPE OF TABLES                    (NTY) : ',I6,/,        #GB
C    +       ' INPUT D.S. MAIL      (NFMAIL ET NIMAIL) : ',2I6,/,       #GB
C    +       ' INPUT D.S. NDL1      (NFNDL1 ET NINDL1) : ',2I6,/,       #GB
C    +       ' INPUT D.S. BDCL      (NFBDCL ET NIBDCL) : ',2I6,/,       #GB
C    +       ' OUTPUT D.S. MUA      (NFMUA  ET NIMUA ) : ',2I6,/,       #GB
C    +       ' NUMBER OF ASSOCIATED TABLES     (NTMUA) : ',I6/)         #GB
C 110 FORMAT(' ** PREPAC : DIAGONAL MATRIX + B.C. IN LINEAR RELATIONS   #GB
C    + => SYMMETRIX NON-DIAGONAL PROFILE MATRIX'/)                      #GB
C 120 FORMAT(/' %% ERROR PREPAC : THE',I6,' PAGES OF FILE NFMUA',       #GB
C    +       I6,' ARE INSUFFICIENT '/' ** REMEDY : INCREASE THE NUMBER',#GB
C    +       ' OF PAGES'/)                                              #GB
C 130 FORMAT(/' %% ERROR PREPAC : THE FICHIER ',I6,' OF ',I6,' PAGES OF'#GB
C    +,I6,' WORDS IS INSUFFICIENT'/'    IT MUST CONTAIN ',I6,' PAGES'/) #GB
C 140 FORMAT(/' %% ERROR PREPAC : THE FILE ',I6,' HAS PAGES OF',        #GB
C    +       I6,' WORDS , ONE LINE OF THE MATRIX NEEDS ',I6,            #GB
C    +       ' WORDS'/' ** REMEDY : CHANGE THE PAGE SIZES OF THE ',     #GB
C    +       'DIRECT ACCESS FILE AND RE-RUN PREPAC'/)                   #GB
C 150 FORMAT (' NUMBER OF WORDS OF THE MATRIX          (LMUA5) : ',I8/  #GB
C    +' MAX DIFFERENCE BETWEEN 2 NODES OF AN ELEMENT    (LBDP) : ',I8/  #GB
C    +' MAX DIFFERENCE BETWEEN 2 D.O.F. OF AN ELEMENT (LBDPDL) : ',I8/  #GB
C    +        ' MAX NUMBER OF NODES PER ELEMENT       (NNOMAX) : ',I8/  #GB
C    +        ' NUMBER OF RHS VECTORS                   (NDSM) : ',I8/  #GB
C    +        ' NUMBER OF WORDS IN C.M. FOR D.S. NDL1 (MCNDL1) : ',I8/  #GB
C    +        ' NUMBER OF WORDS IN C.M. FOR D.S. MUA   (MCMUA) : ',I8/  #GB
C    +        ' NUMBER OF WORDS IN C.M. FOR D.S. B       (MCB) : ',I8/) #GB
C 160 FORMAT(/,' %% ERROR PREPAC : IER = 1 , STOP '/)                   #GB
C 170 FORMAT(' END OF MODULE PREPAC  ',/1X,78('&'))                     #GB
C
  100 FORMAT(1X,78('&')/' MODULE PREPAC : ',20A4)                       #F
  105 FORMAT(' NOMBRE DE DL PAR NOEUD             (ND) : ',I6,/,        #F
     +       ' NOMBRE DE CAS DE CHARGE          (NDSM) : ',I6,/,        #F
     +       ' PRESENCE DE RELATION LINEAIRE   (NCLRL) : ',I6,/,        #F
     +       ' CODE DE STOCKAGE DE LA MATRICE (NCODSA) : ',I6,/,        #F
     +       ' TYPE DES TABLEAUX                 (NTY) : ',I6,/,        #F
     +       ' S.D.E. MAIL          (NFMAIL ET NIMAIL) : ',2I6,/,       #F
     +       ' S.D.E. NDL1          (NFNDL1 ET NINDL1) : ',2I6,/,       #F
     +       ' S.D.E. BDCL          (NFBDCL ET NIBDCL) : ',2I6,/,       #F
     +       ' S.D.S. MUA           (NFMUA  ET NIMUA ) : ',2I6,/,       #F
     +       ' NOMBRE DE TABLEAU ASSOCIE       (NTMUA) : ',I6/)         #F
  110 FORMAT(' ** PREPAC : MATRICE DIAGONALE + C.L. EN RELATION LINEAIRE#F
     + => MATRICE PROFIL SYMETRIQUE NON DIAGONALE'/)                    #F
  120 FORMAT(/' %% ERREUR PREPAC : LES',I6,' PAGES DU FICHIER NFMUA',   #F
     +       I6,' SONT INSUFFISANTES '/' ** REMEDE : MAJORER CE NOMBRE',#F
     +       ' DE PAGES'/)                                              #F
  130 FORMAT(/' %% ERREUR PREPAC : LE FICHIER ',I6,' DE ',I6,' PAGES DE'#F
     +,I6,' MOTS EST INSUFFISANT'/'    IL DOIT CONTENIR ',I6,' PAGES'/) #F
  140 FORMAT(/' %% ERREUR PREPAC : LE FICHIER ',I6,' A DES PAGES DE',   #F
     +       I6,' MOTS , UNE LIGNE DE LA MATRICE NECESSITE ',I6,        #F
     +       ' MOTS'/' ** REMEDE : AUGMENTER LA TAILLE DES PAGES DU ',  #F
     +       'FICHIER EN ACCES DIRECT ET RELANCER PREPAC'/)             #F
  150 FORMAT (' NOMBRE DE MOTS DE LA MATRICE       (LMUA5) : ',I8/      #F
     +    ' DIFFERENCE MAX ENTRE 2 NOEUDS D''UN ELEMENT (LBDP) : ',I8/  #F
     +    ' DIFFERENCE MAX ENTRE 2 D.L. D''UN ELEMENT (LBDPDL) : ',I8/  #F
     +        ' NOMBRE MAX DE NOEUDS D''UN ELEMENT (NNOMAX) : ',I8/     #F
     +        ' NOMBRE DE SECONDS MEMBRES           (NDSM) : ',I8/      #F
     +    ' NOMBRE DE MOTS EN M.C. POUR LA S.D. NDL1 (MCNDL1) : ',I8/   #F
     +    ' NOMBRE DE MOTS EN M.C. POUR LA S.D. MUA   (MCMUA) : ',I8/   #F
     +    ' NOMBRE DE MOTS EN M.C. POUR LA S.D. B       (MCB) : ',I8/)  #F
  160 FORMAT(/,' %% ERREUR PREPAC : IER = 1 , STOP '/)                  #F
  170 FORMAT(' FIN DU MODULE PREPAC  ',/1X,78('&'))                     #F
C
      END
