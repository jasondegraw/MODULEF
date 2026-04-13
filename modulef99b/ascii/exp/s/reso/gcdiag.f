      SUBROUTINE GCDIAG(M,EPS,NOMTA0,NFNDL1,NINDL1,NFBE,NIBE,NFAMAT,
     +                  NIAMAT,NFBS,NIBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : RESOLUTION D'UN SYSTEME LINEAIRE AX=B AVEC A SYMETRIQUE
C   ---   DEFINIE POSITIVE ET STOCKEE SUIVANT LA S.D.E. AMAT
C         (SEULS LES COEFFICIENTS NON NULS SONT STOCKES)
C         METHODE DU GRADIENT CONJUGUE AVEC PRECONDITIONNEMENT
C         DIAGONAL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C   M        : SUPER-TABLEAU DE TRAVAIL
C   EPS      : REEL SIMPLE PRECISION PARAMATRE D ARRET  DES ITERATIONS
C              DU GRADIENT CONJUGUE
C   NOMTA0   : NOM 4 CARACTERES DU TABLEAU D INITIALISATION DU GRADIENT
C              CONJUGUE. TABLEAU (NDSM,NTDL) REEL SIMPLE OU DOUBLE
C              PRECISION SELON LE TYPE DE AMAT6 ET B4
C   NF(NI)SD : FICHIER ET NIVEAU DES SD  NDL1 B
C              AMAT ET B (SORTIE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C  ...................................................................
      CHARACTER*4 CHAR4 ,KINFO*80,TITRE0*80
      DIMENSION M(*),NZB(16),NZAMAT(22)
  100 FORMAT(1X,78('&')/' MODULE GCDIAG : ',20A4)
  110 FORMAT(' PARAMETRE D''ARRET                (EPS) : ',G13.6/
     +       ' NOM DU TABLEAU D''INITIALISATION        : ',A4/
     +       ' S.D.E. B            (NFBE   ET NIBE  ) : ',2I6,/,
     +       ' S.D.E. AMAT         (NFAMAT ET NIAMAT) : ',2I6,/,
     +       ' S.D.S. B            (NFBS   ET NIBS  ) : ',2I6,/)
  120 FORMAT(/' %% ERREUR GCDIAG : UNE DES SD A UN FICHIER NEGATIF ')
  130 FORMAT(/' %% ERREUR GCDIAG : TYPE DES AMAT : ',2I6,
     +       /' CES VALEURS SONT DIFFERENTES ')
  180 FORMAT(/' %% ERREUR GCDIAG : TYPE DE AMAT : ',2I6,' TYPE DE B : '
     +,I6/' CES VALEURS SONT DIFFERENTES ')
  140 FORMAT(/' %% ERREUR GCDIAG : LE TABLEAU : ',A4,' EST DE TYPE : ',
     +I6,' AU LIEU DE : ',I6/
     +' SON NOMBRE DE MOTS EST : ',I10,' AU LIEU DE : ',I10)
  150 FORMAT(' FIN DU MODULE GCDIAG ',/,1X,78('&'))
  170 FORMAT(/' INITIALISATION DU GRADIENT CONJUGUE A ZERO '/)
  190 FORMAT(/' INITIALISATION DU GRADIENT CONJUGUE AVEC : ',A4/)
  200 FORMAT(/' %% ERREUR GCDIAG : NOMBRE D.L. DE B : ',I10,
     +' CELUI DE AMAT : ',I10,' ( FICHIER ',I5,' ) '/)
  230 FORMAT(/' %% ERREUR GCDIAG : CODE DE STOCKAGE : ',I4,' <0 ',
     +'INTERDIT'/)
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      TITRE0 = KINFO('TITRE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) TITRE0
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) EPS,NOMTA0,NFBE,NIBE,
     +     NFAMAT,NIAMAT,NFBS,NIBS
C
      IF (NFAMAT .LT.0 .OR.  NFBE .LT. 0 .OR. NFBS .LT. 0) THEN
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
C      NTDL = M(IAB2+9)   OPTIM
C
C     RESTAURATION DE LA  S.D.E. AMAT
C     -----------------------------------
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,ICAMAT,NCAMAT)
      IAMAT2 = NZAMAT(9)
      IAMAT4 = NZAMAT(15)
      IAMAT5 = NZAMAT(18)
      LMAT5  = NZAMAT(19)
      IAMAT6 = NZAMAT(21)
      IF(NFAMAT.GT.0) READ(NFAMAT) LE,(M(IAMAT6-1+I),I=1,LE)
      NCODSA = M(IAMAT2+5)
      NTYTA  = M(IAMAT2+1)
      NOE1   = M(IAMAT2 + 7) + 1
      NTDL   = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     COHERENCE DES DONNEES
C     ---------------------
      IF ( M(IAMAT2) .NE. NTDL ) THEN
         WRITE (IMPRIM,200) NTDL,M(IAMAT2),NFAMAT
         STOP
      END IF
C
      IF ( NCODSA .LE. 0 ) THEN
         WRITE (IMPRIM,230) NCODSA
         STOP
      END IF
C
       IF (NTYB .NE. NTYTA) THEN
         WRITE (IMPRIM,180) NTYTA,NTYB
         STOP
C
      END IF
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
C     LES TABLEAUX DE TRAVAIL
C     -----------------------
      LE    = NTDL * NBREMO
      CALL READRE(NTYB,':VGC',IAVGC,4 * LE,M,I)
      IARGC = IAVGC + LE
      IAZGC = IARGC + LE
      IAXGC = IAZGC + LE
C
C     RECHERCHE DU TABLEAU NOMTA0 POUR L INITIALISATION DU GRADIENT CONJ
C     ------------------------------------------------------------------
      LB4 = LE * NDSM
      CALL TROUVE(NTYTA,CHAR4(NOMTA0),IATAB0,LTAB0,I,M)
      IF (IATAB0 .NE. 0) THEN
C        IL EXISTE UN TAB D'INITIALISATION
C        ---------------------------------
         INITB0 = 1
         IF (NTYTA. NE. NTYB .OR. LTAB0 .NE. LB4) THEN
             WRITE (IMPRIM,140) NOMTA0,NTYTA,NTYB,LTAB0,LB4
             STOP
         END IF
         IF(IMPRE .NE. 0) WRITE (IMPRIM,190) NOMTA0
      ELSE
C        INITIALISATION A ZERO
C        ---------------------
         INITB0 = 0
         IATAB0 = 1
         IF(IMPRE.NE.0) WRITE (IMPRIM,170)
      END  IF
C
C     APPEL DE L ALGORITHME
C     ---------------------
      IF (NTYB .EQ. 2) THEN
         CALL GCDIAR(EPS,NTDL,LMAT5,
     +            NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,INITB0,
     +            M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
      ELSE IF (NTYB .EQ. 5) THEN
         CALL GCDIAD(EPS,NTDL,LMAT5,
     +            NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,INITB0,
     +            M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
      END IF
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
      CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF(NFBS.GT.0)  WRITE (NFBS) LB4,(M(IAB4-1+I),I=1,LB4)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
      END
