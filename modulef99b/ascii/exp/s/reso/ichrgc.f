      SUBROUTINE ICHRGC(M,EPS,NOMTA0,NCLRL,NFBDCL,NIBDCL,NFNDL1,NINDL1,
     +                  NFBE,NIBE,NFAMAC,NIAMAC,NFAMAT,NIAMAT,NFBS,NIBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : RESOLUTION D'UN SYSTEME LINEAIRE AX=B AVEC A SYMETRIQUE
C   ---   DEFINIE POSITIVE ET STOCKEE SUIVANT LA S.D.E. AMAT
C         (SEULS LES COEFFICIENTS NON NULS SONT STOCKES)
C         METHODE DU GRADIENT CONJUGUE AVEC PRECONDITIONNEMENT
C         CHOLESKY INCOMPLET
C         ((A)) * (X) = (B) DEVIENT ((L * TL )) ** -1 * ((A)) * (X) =
C                                   ((L * TL )) ** -1 *  (B)
C         OU CROUT INCOMPLET        ((L * D * TL)) ** -1 * ((A)) * (X)
C                                 = ((L * D * TL)) ** -1 *  (B)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C   M      : SUPER-TABLEAU DE TRAVAIL
C   EPS    : REEL SIMPLE PRECISION PARAMATRE D ARRET  DES ITERATIONS
C            DU GRADIENT CONJUGUE
C   NOMTA0 : NOM 4 CARACTERES DU TABLEAU D INITIALISATION DU GRADIENT
C            CONJUGUE. TABLEAU (NDSM,NTDL) REEL SIMPLE OU DOUBLE
C            PRECISION SELON LE TYPE DE AMAT6 ET B4
C   NCLRL  : NBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C            CE PARAMETRE PERMET UN RETOUR AUX INCONNUES INITIALES S IL
C            EST STRICTEMENT POSITIF
C   NF(NI)SD : FICHIER ET NIVEAU DES SD BDCL NDL1 B
C              AMAT  (PRECONDITIONNEE) AMAT ET B (SORTIE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET  LABO ANALYSE NUMERIQUE PARIS DECEMBRE 79
C                 MODIFIE MARINA VIDRASCU INRIA 1989
C  ...................................................................
      CHARACTER*4 CHAR4 ,KINFO*80,TITRE0*80
      EXTERNAL DRCHID,DRCHIR,DRCRID,DRCRIR
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      DIMENSION M(*),NZB(16),NZAMAT(22),NZBDCL(22)
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      TITRE0 = KINFO('TITRE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) TITRE0
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) EPS,NOMTA0,NCLRL,
     +  NFBDCL,NIBDCL,NFBE,NIBE,NFAMAC,NIAMAC,NFAMAT,NIAMAT,NFBS,NIBS
C
      IF (NFAMAT .LT.0 .OR. NFAMAC .LT. 0 .OR. NFBE .LT. 0
     +   .OR. NFBS .LT. 0) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
C
C     RESTAURATION DE LA S.D.E. B
C     ---------------------------
      CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      IAB2 = M(ICBE+8)
      IAB4 = M(ICBE+14)
      IF(NFBE.GT.0) READ(NFBE) LE,(M(IAB4-1+I),I=1,LE)
      NTYB = M(IAB2  )
      NDSM = M(IAB2+2)
      ND   = M(IAB2+8)
      NTDL = M(IAB2+9)
C
C
C     RESTAURATION DES  S.D.E. AMAT
C     ------------------------------
      CALL SDREST(M,'AMAT',NFAMAC,NIAMAC,NZAMAT,22,NCAMAC,ICAMAC)
      IAMAT2 = M(ICAMAC+8)
      IAC4   = M(ICAMAC+14)
      IAC5   = M(ICAMAC+17)
C      LMAT5  = M(ICAMAC+18)     OPTIM
      IAC6   = M(ICAMAC+20)
      IF(NFAMAC.GT.0) READ(NFAMAC) LE,(M(IAC6-1+I),I=1,LE)
      NCODSC = M(IAMAT2+5)
      NTYTA  = M(IAMAT2+1)
      NOE1   = M(IAMAT2 + 7) + 1
      I      = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
      NFACTO = M(IAMAT2 + 9)
      IF(IMPRE.NE.0) WRITE (IMPRIM,210) NFACTO
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,NCAMAT,ICAMAT)
      IAMAT2 = M(ICAMAT+8)
      IAMAT4 = M(ICAMAT+14)
      IAMAT5 = M(ICAMAT+17)
      IAMAT6 = M(ICAMAT+20)
      IF(NFAMAT.GT.0) READ(NFAMAT) LE,(M(IAMAT6-1+I),I=1,LE)
      NCODSA = M(IAMAT2+5)
C
C     COHERENCE DES DONNEES
C     ---------------------
      IF (NTYTA .NE. M(IAMAT2+1)) THEN
         WRITE (IMPRIM,130) NTYTA,M(IAMAT2+1)
         STOP
      END IF
C
      IF ( NFACTO .LT. 1 .OR. NFACTO .GT. 2 ) THEN
         WRITE (IMPRIM,220) NFACTO
         STOP
      END IF
C
      IF ( NCODSC .LT. 0 ) THEN
         WRITE (IMPRIM,230) NCODSC
         STOP
      END IF
C
      IF ( NIAMAC .EQ. NIAMAT ) THEN
         WRITE (IMPRIM,240)
         STOP
      END IF
C
      IF (NTYB .NE. NTYTA) THEN
         WRITE (IMPRIM,180) NTYTA,NTYB
         STOP
      END IF
C
      IF ( M(IAMAT2) .NE. NTDL ) THEN
         WRITE (IMPRIM,200) NTDL,M(IAMAT2),NFAMAC
         STOP
      END IF
C
      CALL TYPMOT(NTYB,NBREMO)
C
C     PREPARATION DE LA S.D.S B
C     -------------------------
      IF (NIBE .NE. NIBS) THEN
C
C        SDE ET SDS B SONT DISTINCTES  COPIE DES 5 PREMIERS TABLEAUX
C
         CALL COPISD(M,'B   ',5,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
         CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      ELSE
C
         NCBS       = NCBE
         ICBS       = ICBE
      END IF
      IAB4 = M(ICBS+14)
C
      IF (NCODSA .NE. 0) THEN
C
C        LA MATRICE  EST SYMETRIQUE
C        -----------------------------
C
C        LES TABLEAUX DE TRAVAIL
C        -----------------------
         LE    = NTDL * NBREMO
         CALL READRE(NTYB,':VGC',IAVGC,4 * LE,M,I)
         IARGC = IAVGC + LE
         IAZGC = IARGC + LE
         IAXGC = IAZGC + LE
C
C        RECHERCHE DU TABLEAU NOMTA0 POUR L'INITIALISATION
C        -------------------------------------------------
         LB4 = LE * NDSM
         CALL TROUVE(NTYTA,CHAR4(NOMTA0),IATAB0,LTAB0,I,M)
         IF (IATAB0 .NE. 0) THEN
C           IL EXISTE UN TAB D'INITIALISATION
C           ---------------------------------
            INITB0 = 1
            IF (NTYTA. NE. NTYB .OR. LTAB0 .NE. LB4) THEN
               WRITE (IMPRIM,140) NOMTA0,NTYTA,NTYB,LTAB0,LB4
               STOP
            END IF
            IF(IMPRE .NE. 0) WRITE (IMPRIM,190) NOMTA0
         ELSE
C           LE TABLEAU N'EXISTE PAS
C           -----------------------
            INITB0 = 0
            IATAB0 = 1
            IF(IMPRE.NE.0) WRITE (IMPRIM,170)
         END  IF
C
C        APPEL DE L ALGORITHME
C        ---------------------
         DEBUT = DINFO('CPU')
         IF (NTYB .EQ. 2) THEN
            IF (NFACTO .EQ. 1) THEN
            CALL ICHR1R(EPS,NTDL,NCODSC,M(IAC4),M(IAC5),M(IAC6),DRCHIR,
     +            NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,INITB0,
     +            M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
            ELSE  IF (NFACTO .EQ. 2) THEN
            CALL ICHR1R(EPS,NTDL,NCODSC,M(IAC4),M(IAC5),M(IAC6),DRCRIR,
     +            NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,INITB0,
     +            M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
            END IF
C
         ELSE IF (NTYB .EQ. 5) THEN
            IF (NFACTO .EQ. 1) THEN
            CALL ICHR1D(EPS,NTDL,NCODSC,M(IAC4),M(IAC5),M(IAC6),DRCHID,
     +            NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,INITB0,
     +            M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
            ELSE IF (NFACTO .EQ. 2) THEN
            CALL ICHR1D(EPS,NTDL,NCODSC,M(IAC4),M(IAC5),M(IAC6),DRCRID,
     +            NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,INITB0,
     +            M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
            END IF
         END IF
         FIN = DINFO('CPU')
         TEMPS=FIN-DEBUT
       ELSE IF (NCODSA .EQ. 0) THEN
C
C        MATRICE DIAGONALE
C        -----------------
         DEBUT = DINFO('CPU')
         IF (NTYB .EQ. 2) THEN
            CALL AXEBDR(NTDL,NDSM,M(IAMAT6),M(IAB4),M(IAB4))
         ELSE IF (NTYB .EQ. 5) THEN
             CALL AXEBDD(NTDL,NDSM,M(IAMAT6),M(IAB4),M(IAB4))
         END IF
         FIN = DINFO('CPU')
         TEMPS=FIN-DEBUT
      END IF
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
C
C     RETOUR EVENTUEL AUX D.L. INITIAUX
C     ---------------------------------
      IF (NCLRL .NE. 0) THEN
C
C     EXISTENCE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C     -----------------------------------------------------
         CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,
     +               LE,I)
         NOE1 = M(IAB2+6)+1
         ND   = M(IAB2+8)
         NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
         IF (NTYB .EQ. 2) THEN
            CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB4),NZBDCL(2))
         ELSE IF (NTYB .EQ. 5) THEN
            CALL RADLID(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB4),NZBDCL(2))
         END IF
      END IF
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF(NFBS.GT.0)  WRITE (NFBS) LB4,(M(IAB4-1+I),I=1,LB4)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE ICHRGC : ',20A4)                       #GB
C 110 FORMAT(' TERMINATION PARAMETER            (EPS) : ',G13.6/        #GB
C    +       ' NAME OF INITIALISATION ARRAY           : ',A4/           #GB
C    +       ' NUMBER OF LINEAR COMBINATIONS  (NCLRL) : ',I6/           #GB
C    +       ' INPUT D.S. BDCL    (NFBDCL AND NIBDCL) : ',2I6,/,        #GB
C    +       ' INPUT D.S. B       (NFBE   AND NIBE  ) : ',2I6,/,        #GB
C    +       ' INPUT D.S. AMAT    (NFAMAC AND NIAMAC) : ',2I6,/,        #GB
C    +       ' INPUT D.S. AMAT    (NFAMAT AND NIAMAT) : ',2I6,/,        #GB
C    +       ' OUTPUT D.S. B      (NFBS   AND NIBS  ) : ',2I6,/)        #GB
C 120 FORMAT(/' %% ERROR ICHRGC : ONE OF THE D.S. HAS A NEGATIVE FILE') #GB
C 130 FORMAT(/' %% ERROR ICHRGC : AMAT TYPE    : ',2I6,                 #GB
C    +       /' THESE VALUES ARE DIFFERENT ')                           #GB
C 180 FORMAT(/' %% ERROR ICHRGC : AMAT TYPE    : ',2I6,' B TYPE : '     #GB
C    +,I6/' THESE VALUES ARE DIFFERENT ')                               #GB
C 140 FORMAT(/' %% ERROR ICHRGC : THE ARRAY : ',A4,'IS OF TYPE : ',     #GB
C    +I6,' INSTEAD OF : ',I6/                                           #GB
C    +' ITS NUMBER OF WORDS IS : ',I10,' INSTEAD OF : ',I10)            #GB
C 150 FORMAT(' END OF MODULE ICHRGC ',/,1X,78('&'))                     #GB
C 170 FORMAT(/' INITIALISATION OF CONJUGATE GRADIENT TO ZERO '/)        #GB
C 190 FORMAT(/' INITIALISATION OF CONJUGATE GRADIENT WITH : ',A4/)      #GB
C 160 FORMAT(' %% ERROR ICHRGC :  THE STRUCTURE AMAT OF SUPPORT',I4,    #GB
C    +'   OF LEVEL',I4,'  IS STORED FOLLOWING NCODSA  : ',I4)           #GB
C 200 FORMAT(/' %% ERROR ICHRGC : NUMBER OF D.O.F. OF B : ',I10,        #GB
C    +' THAT OF AMAT : ',I10,' ( FILE ',I5,' ) '/)                      #GB
C 210 FORMAT(' FACTORISATION :  1 CHOLESKY, 2 CROUT (NFACTO) : ',I6/)   #GB
C 220 FORMAT(/' %% ERROR ICHRGC : FACTORISATION ',I5,' INSTEAD OF 1 OR' #GB
C    +,' 2 IN THE INPUT D.S. AMATC '/)                                  #GB
C 230 FORMAT(/' %% ERROR ICHRGC : STORAGE CODE : ',I4,' <0 ',           #GB
C    +'FORBIDDEN'/)                                                     #GB
C 240 FORMAT(/' %% ERROR ICHRGC : THE 2 D.S. AMAT MUST BE ',            #GB
C    +'N OF DIFFERENT LEVELS '/)                                        #GB
C1234 FORMAT(' ** RESOLUTION EXECUTION TIME ',T45,D15.6,' S **')        #GB
C                                                                       #GB
C
  100 FORMAT(1X,78('&')/' MODULE ICHRGC : ',20A4)                       #F
  110 FORMAT(' PARAMETRE D''ARRET                (EPS) : ',G13.6/       #F
     +       ' NOM DU TABLEAU D''INITIALISATION        : ',A4/          #F
     +       ' NOMBRE DE COMBINAISON LINEAIRE (NCLRL) : ',I6/           #F
     +       ' S.D.E. BDCL         (NFBDCL ET NIBDCL) : ',2I6,/,        #F
     +       ' S.D.E. B            (NFBE   ET NIBE  ) : ',2I6,/,        #F
     +       ' S.D.E. AMAT         (NFAMAC ET NIAMAC) : ',2I6,/,        #F
     +       ' S.D.E. AMAT         (NFAMAT ET NIAMAT) : ',2I6,/,        #F
     +       ' S.D.S. B            (NFBS   ET NIBS  ) : ',2I6,/)        #F
  120 FORMAT(/' %% ERREUR ICHRGC : UNE DES SD A UN FICHIER NEGATIF ')   #F
  130 FORMAT(/' %% ERREUR ICHRGC : TYPE DES AMAT : ',2I6,               #F
     +       /' CES VALEURS SONT DIFFERENTES ')                         #F
  180 FORMAT(/' %% ERREUR ICHRGC : TYPE DE AMAT : ',2I6,' TYPE DE B : ' #F
     +,I6/' CES VALEURS SONT DIFFERENTES ')                             #F
  140 FORMAT(/' %% ERREUR ICHRGC : LE TABLEAU : ',A4,' EST DE TYPE : ', #F
     +I6,' AU LIEU DE : ',I6/                                           #F
     +' SON NOMBRE DE MOTS EST : ',I10,' AU LIEU DE : ',I10)            #F
  150 FORMAT(' FIN DU MODULE ICHRGC ',/,1X,78('&'))                     #F
  170 FORMAT(/' INITIALISATION DU GRADIENT CONJUGUE A ZERO '/)          #F
  190 FORMAT(/' INITIALISATION DU GRADIENT CONJUGUE AVEC : ',A4/)       #F
  160 FORMAT(' %% ERREUR ICHRGC :  LA STRUCTURE AMAT DE SUPPORT',I4,    #F
     +'   DE NIVEAU',I4,'  EST STOCKEE SUIVANT NCODSA  : ',I4)          #F
  200 FORMAT(/' %% ERREUR ICHRGC : NOMBRE D.L. DE B : ',I10,            #F
     +' CELUI DE AMAT : ',I10,' ( FICHIER ',I5,' ) '/)                  #F
  210 FORMAT(' FACTORISATION :  1 CHOLESKY, 2 CROUT (NFACTO) : ',I6/)   #F
  220 FORMAT(/' %% ERREUR ICHRGC : FACTORISATION ',I5,' AU LIEU DE 1 OU'#F
     +,' 2 DANS LA S.D.E. AMATC '/)                                     #F
  230 FORMAT(/' %% ERREUR ICHRGC : CODE DE STOCKAGE : ',I4,' <0 ',      #F
     +'INTERDIT'/)                                                      #F
  240 FORMAT(/' %% ERREUR ICHRGC : LES 2 S.D. AMAT DOIVENT ETRE DE ',   #F
     +'NIVEAUX DIFFERENTS '/)                                           #F
 1234 FORMAT(' ** TEMPS CALCUL RESOLUTION ',T45,D15.6,' S **')          #F
C
      END
