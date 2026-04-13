      SUBROUTINE CHOLPS(M,EPS,NENTRE,NFNDL1,NINDL1,NFMUA,NIMUA,
     +                  NFMUAS,NIMUAS,NRETOU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : FACTORISATION DE CHOLESKY D UNE MATRICE DEFINIE POSITIVE
C   ---   SYMETRIQUE STOCKEE SOUS FORME PROFIL
C         LA MATRICE PEUT ETRE DIAGONALE
C                  A = L * TL   L TRIANGULAIRE INFERIEURE
C         MATRICE NUMEROTEE DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROIT
C         MU(I+1) ADRESSE DU COEF DIAGONAL DU D.L. I
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         LES FICHIERS MUA MUAS SONT EN ACCES DIRECT
C         SI A EST DIAGONALE PAS DE FACTORISATION
C
C   PARAMETRES D ENTREE:
C   --------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  EPS    : PRECISION DU MOT MEMOIRE
C  NENTRE : 0 => RETOUR AU PROGRAMME APPELANT SI UN PIVOT < EPS
C           1 =>LES CALCULS CONTINUENT MEME SI UN PIVOT < EPS
C  NFNDL1 : INDICATEUR DE SUPPORT DE LA S.D NDL1 EN ENTREE (>=0)
C  NINDL1 : NIVEAU DE LA S.D.E NDL1
C  NFMUA  : INDICATEUR DE SUPPORT DE LA S.D MUA  EN ENTREE (<0)
C  NIMUA  : NIVEAU DE LA S.D.E MUA
C  NFMUAS : INDICATEUR DE SUPPORT DE LA S.D MUA  EN SORTIE (<0)
C  NIMUAS : NIVEAU DE LA S.D.S MUA
C
C   PARAMETRES DE SORTIE:
C   ---------------------
C  NRETOU= 0 EN SORTIE SI AUCUN PIVOT < EPS
C          1    ''        UN PIVOT < EPS
C  EN FAIT LE TEST SUR LE PIVOT EST RELATIF   ABS(A-SA)/A
C
C  ATTENTION : SI NFMUAE NON EGAL NFMUAS ALORS LE NBRE DE MOTS DE LEURS
C  ----------- PAGES DOIT ETRE EGAL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR: A.PERRONNET LAN189 PARIS  NOVEMBRE 1979
C ......................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      DIMENSION M(*),NZMUA(19)
      COMMON/ALMUA/NEMUA,NMUA0,IAMUA0,LMUA0,NMUA1,IAMUA1,LMUA1,
     +                   NMUA2,IAMUA2,LMUA2,NMUA3,IAMUA3,LMUA3,
     +                   NMU  ,IAMU  ,LMU  ,NA   ,IAA   ,LA
      EQUIVALENCE (NEMUA,NZMUA(1))
C
      KTITRE = KINFO ('TITRE')
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO ('I')
C
C     IMPRESSION DU TITRE ET DES PARAMETRES D APPEL
C     ---------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) EPS,NENTRE,NFNDL1,NINDL1,
     +                    NFMUA,NIMUA,NFMUAS,NIMUAS
C
C     RESTAURATION DE LA S.D.E. MUA
C     -----------------------------
      IF ( NFMUA .GE. 0  .OR.  NFMUAS .GE. 0 ) THEN
         WRITE (IMPRIM,120) NFMUA,NFMUAS
         STOP
      END IF
C
      CALL SDREST(M,'MUA ',NFMUA,NIMUA,NZMUA,19,NCMUA,ICMUA)
      NTY    = M(IAMUA2)
      NBLOC  = M(IAMUA2+1)
      CALL TYPMOT(NTY,NBREMO)
      NCODST = M(IAMUA2+5)
      IF ( NCODST .LE. 0 ) THEN
         WRITE (IMPRIM,140) NCODST
         STOP
      ELSE IF ( NCODST .EQ. 0 ) THEN
         WRITE (IMPRIM,130)
         RETURN
      END IF
C
C     INITIALISATION DE LA S.D.E NDL1
C     -------------------------------
      ND   = M(IAMUA2+8)
      NOE1 = M(IAMUA2+9) + 1
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     LES NIVEAUX SONT ILS EGAUX ?
C     ----------------------------
      N = LA
      IF ( NIMUA .NE. NIMUAS ) THEN
C
      CALL COPISD(M,'MUA ',5,NIMUA,NCMUA,ICMUA,NIMUAS,NCMUAS,ICMUAS)
      CALL INICSD(M,'MUA ',NIMUAS,NZMUA,19,NCMUAS,ICMUAS)
      ELSE
         NCMUAS = NCMUA
         ICMUAS = ICMUA
      END IF
C
      NFMUD=-NFMUAS
      IPROT=0
      CALL OUVDIR(NFMUD,NBPAGE,LPAGE,I,IPROT,M)
      LA = MAX0(LPAGE ,N)
      CALL READRE(NTY,CHAR4(NA),IAA,LA,M,I)
      M(IAMUA0+30)=MAX0(3,M(IAMUA0+30)+1)
      CALL SDSAUV(M,'MUA ',NFMUAS,NIMUAS,NZMUA,19,NCMUAS,ICMUAS,
     +        I)
C
C     COPIE DE NFMUA DANS NFMUAS SI NIVEAUX NON  EGAUX
C     ------------------------------------------------
      IF(NFMUA.EQ.NFMUAS) GOTO 19
      CALL OUVDIR(-NFMUA,NBPAGE,LPAG ,I,IPROT,M)
      IF ( LPAGE .NE. LPAG ) THEN
         WRITE (IMPRIM,160) LPAG,LPAGE
         STOP
      END IF
C
      DO 17 I=1,NBLOC
         CALL LECDIR(-NFMUA,NEMUA+I,M(IAA))
         CALL ECRDIR( NFMUD,NEMUA+I,M(IAA))
   17 CONTINUE
C
C     INITIALISATION DES TABLEAUX DE GESTION DE LA MEMOIRE PAGINEE
C     ------------------------------------------------------------
   19 NBMAPA=NBLOC
      NUMPAG=1
      CALL INITMP(M,NUMPAG,NBMAPA,LPAGE,NTY,CHAR4(NA),IAA,IMPRE,
     +   N,IANPAG)
      IF(N.GE.2 .OR. (NBLOC.EQ.1 .AND. N.EQ.1)) GOTO 20
         WRITE (IMPRIM,170)
         STOP
C
C     APPEL CHOLESKY M.S
C     ------------------
   
   20 N=N-1
      DEBUT = DINFO('CPU')
      CALL CHOLMS(M,NTY,NTDL,NBLOC,M(IAMUA3),M(IAMU),M(IAA),NFMUAS,
     +NEMUA,N,M(IANPAG+NBMAPA+1),M(IANPAG+2*NBMAPA+1),LPAGE,EPS,NENTRE,
     +NRETOU)
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
C
      IF(N.LE.0) GOTO 73
            DO 74 I=1,N
            CALL TUER(CHAR4(M(IANPAG+I)),M)
   74       CONTINUE
   73 NUMPAG=INCANO(':MPZ',NUMPAG,3)
      CALL TUER(CHAR4(NUMPAG),M)
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE CHOLPS : ',20A4)                       #GB
C 110 FORMAT(/,' PRECISION                    (EPS) : ',G15.7,/,        #GB
C    +         ' RETURN OPTION             (NENTRE) :',I6,/,            #GB
C    +         ' INPUT D.S. NDL1 (NFNDL1 ET NINDL1) :',2I6,/,           #GB
C    +         ' INPUT D.S. MUA  (NFMUAE ET NIMUAE) :',2I6,/,           #GB
C    +         ' OUTPUT D.S. MUA (NFMUAS ET NIMUAS) :',2I6/)            #GB
C 120 FORMAT(/' %% ERROR CHOLPS : THE FILES NFMUAE ',I6,                #GB
C    +        ' AND NFMUAS ',I6,/,                                      #GB
C    +    20X,' MUST BOTH BE NEGATIVE ',/)                              #GB
C 130 FORMAT(/' %% WARNING CHOLPS : THE MATRIX OF THE INPUT D.S. MUA',  #GB
C    +' IS DIAGONAL : NO MODIFICATIONS')                                #GB
C 140 FORMAT(/' %% ERROR CHOLPS :  THE MATRIX IS NOT SYMMETRIC          #GB
C    + (NCOSDT) :',I6/)                                                 #GB
C 160 FORMAT(/' %% ERROR CLIMPS : LPAGE OF NFMUAE : ',I16/              #GB
C    +        ' LPAGE OF NFMUAS : ',I6/                                 #GB
C    +        ' THE NUMBER OF MOTS OF THES EPAGES MUST BE EGAL'/)       #GB
C 170 FORMAT(/' %% ERROR CHOLPS : THE SIZE OF THE SUPER ARRAY M',       #GB
C    +' IS INSUFFICIENT'/)                                              #GB
C 150 FORMAT(' END OF MODULE CHOLPC ',/,1X,78('&'))                     #GB
C1234 FORMAT(' ** FACTORISATION EXECUTION TIME ',T45,D15.6,' S **')     #GB
C
  100 FORMAT(1X,78('&')/' MODULE CHOLPS : ',20A4/1X,78('&'))            #F
  110 FORMAT(/,' PRECISION DU MOT MEMOIRE  (EPS) : ',G15.7,/,           #F
     +         ' OPTION DE RETOUR       (NENTRE) :',I6,/,               #F
     +         ' SDE NDL1     (NFNDL1 ET NINDL1) :',2I6,/,              #F
     +         ' SDE MUA      (NFMUAE ET NIMUAE) :',2I6,/,              #F
     +         ' SDS MUA      (NFMUAS ET NIMUAS) :',2I6/)               #F
  120 FORMAT(/' %% ERREUR CHOLPS : LES FICHIERS NFMUAE ',I6,            #F
     +        ' ET NFMUAS ',I6,/,                                       #F
     +    20X,' DOIVENT ETRE TOUS DEUX NEGATIFS '/)                     #F
  130 FORMAT(/' ** WARNING CHOLPS : LA MATRICE DE S.D.E MUA',           #F
     +' EST DIAGONALE : PAS DE MODIFICATIONS '/)                        #F
  140 FORMAT(/' %% ERREUR CHOLPS :  LA MATRICE N''EST PAS SYMETRIQUE    #F
     + (NCOSDT) :',I6/)                                                 #F
  160 FORMAT(/' %% ERREUR CLIMPS : LPAGE DE NFMUAE : ',I16/             #F
     +        ' LPAGE DE NFMUAS : ',I6/                                 #F
     +        ' CE NOMBRE DE MOTS DES PAGES DOIT ETRE EGAL'/)           #F
  170 FORMAT(/' %% ERREUR CHOLPS : SUPER-TABLEAU M TROP PETIT '/)       #F
  150 FORMAT(1X,78('&')/' FIN DU MODULE CHOLPS ',/,1X,78('&'))          #F
 1234 FORMAT(' ** TEMPS CALCUL FACTORISATION ',T45,D15.6,' S **')       #F
      END
