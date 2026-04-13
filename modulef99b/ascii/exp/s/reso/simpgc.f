      SUBROUTINE SIMPGC(M,EPS,NOMTA0,NCLRL,NFBDCL,NIBDCL,NFNDL1,NINDL1,
     +                  NFBE,NIBE,NFAMAT,NIAMAT,NFBS,NIBS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : RESOLUTION D'UN SYSTEME LINEAIRE AX=B AVEC A SYMETRIQUE
C   ----- DEFINIE POSITIVE ET STOCKEE SUIVANT LA S.D.E. AMAT
C         (SEULS LES COEFFICIENTS NON NULS SONT STOCKES)
C         METHODE DU GRADIENT CONJUGUE SANS PRECONDITIONNEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C   M      : SUPER-TABLEAU DE TRAVAIL
C   EPS    : REEL SIMPLE PRECISION PARAMETRE D ARRET DES ITERATIONS
C            DU GRADIENT CONJUGUE
C   NOMTA0 : NOM 4 CARACTERES DU TABLEAU D INITIALISATION DU GRADIENT
C            CONJUGUE. TABLEAU (NDSM,NTDL) REEL SIMPLE OU DOUBLE
C            PRECISION SELON LE TYPE DE AMAT6 ET B4
C   NCLRL  : NBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C            CE PARAMETRE PERMET UN RETOUR AUX INCONNUES INITIALES S IL
C            EST STRICTEMENT POSITIF
C   NF(NI)SD : FICHIER ET NIVEAU DES SD BDCL NDL1 B AMAT B (SORTIE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET  LABO ANALYSE NUMERIQUE PARIS DECEMBRE 79
C ......................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80
      DIMENSION M(*),NZB(16),NZAMAT(22) ,NZBDCL(22)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LMAT0,NAMAT1,IAMAT1,LMAT1,
     +                     NAMAT2,IAMAT2,LMAT2,NAMAT3,IAMAT3,LMAT3,
     +                     NAMAT4,IAMAT4,LMAT4,NAMAT5,IAMAT5,LMAT5,
     +                     NAMAT6,IAMAT6,LMAT6
      EQUIVALENCE (NEB,NZB(1)),(NEAMAT,NZAMAT(1))
C
      KTITRE = KINFO ('TITRE')
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO ('I')
C
C     IMPRESSION DU TITRE ET DES PARAMETRES D APPEL
C     ---------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) KTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) EPS,NOMTA0,NCLRL,
     +          NFBDCL,NIBDCL,NFBE,NIBE,NFAMAT,NIAMAT,NFBS,NIBS
C
      IF(NFAMAT.GE.0 .AND. NFBE.GE.0 .AND. NFBS.GE.0) GOTO 6
         WRITE (IMPRIM,120)
         STOP
C
C     MISE EN M.C. DE LA S.D.E. B
C     ---------------------------
    6 CALL SDREST(M,'B   ',NFBE,NIBE,NZB,16,NCBE,ICBE)
      IF(NFBE.GT.0) READ(NFBE) LE,(M(IAB4-1+I),I=1,LE)
      NTYB  = M(IAB2  )
      NDSM  = M(IAB2+2)
      ND    = M(IAB2+8)
C      NTDL  = M(IAB2+9)    OPTIM
C
C     MISE EN MC DE LA SDE AMAT
C     -------------------------
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,I,LE)
      IF(NFAMAT.GT.0) READ(NFAMAT) LE,(M(IAMAT6-1+I),I=1,LE)
      NCODSA= M(IAMAT2+5)
      NTYTA = M(IAMAT2+1)
      NOE1  = M(IAMAT2 + 7) + 1
      NTDL  = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C     COHERENCE DES DONNEES
C     ---------------------
      IF ( NTYB .NE. NTYTA ) THEN
         WRITE (IMPRIM,130) NTYTA,NTYB
         STOP
      END IF
C
      CALL TYPMOT(NTYB,NBREMO)
      IF ( NIBE .NE. NIBS ) THEN
C
C     SDE ET SDS B SONT DISTINCTES  COPIE DES 5 PREMIERS TABLEAUX
C
        CALL COPISD(M,'B   ',5,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
        CALL INICSD(M,'B   ',NIBS,NZB,16,NCBS,ICBS)
      ELSE
         M(IAB0+30) = M(IAB0+30)+1
         NCBS = NCBE
         ICBS = ICBE
      END IF
C
      IF(NCODSA.EQ.0) GO TO 1
C
C     LA MATRICE N EST PAS DIAGONALE
C     ------------------------------
      IAVGC=0
      LE = NTDL * NBREMO
      CALL READRE(NTYB,':VGC',IAVGC,4 * LE,M,I)
      IARGC=IAVGC + LE
      IAZGC=IARGC + LE
      IAXGC=IAZGC + LE
C
C     RECHERCHE DU TABLEAU NOMTA0 POUR L INITIALISATION DU GRADIENT CONJ
C     ------------------------------------------------------------------
      INITB0 = 1
      NOMBS = INCANO('B  4',NIBS,3)
      IF ( NOMBS . EQ . NOMTA0)  GO TO  41
      CALL TROUVE(NTYTA,CHAR4(NOMTA0),IATAB0,LTAB0,I,M)
      LE = LE * NDSM
      IF(IATAB0.GT.0) GOTO 17
   41 INITB0 = 0
      IATAB0 = 1
      IF(IMPRE.NE.0) WRITE (IMPRIM,160)
      GOTO 13
   17 IF(NTYTA.EQ.NTYB .AND. LTAB0.EQ.LE) GOTO 13
         WRITE (IMPRIM,140) NOMTA0,NTYTA,NTYB,LTAB0,LE
         STOP
C
C     APPEL DE L ALGORITHME
C     ---------------------
 13   DEBUT = DINFO('CPU')
      IF(NTYB.GE.5) THEN
         CALL SIMGCD(EPS,NTDL,NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,
     +     INITB0,M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
      ELSE
         CALL SIMGCR(EPS,NTDL,NCODSA,M(IAMAT4),M(IAMAT5),M(IAMAT6),NDSM,
     +     INITB0,M(IATAB0),M(IAVGC),M(IARGC),M(IAZGC),M(IAXGC),M(IAB4))
      ENDIF
      FIN = DINFO('CPU')
      TEMPS=FIN-DEBUT
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1234) TEMPS
C
      GOTO 10
C
C     MATRICE DIAGONALE
C     -----------------
    1 IF(NTYB.GE.5) GOTO 16
      CALL AXEBDR(NTDL,NDSM,M(IAMAT6),M(IAB4),M(IAB4))
      GOTO 12
   16 CALL AXEBDD(NTDL,NDSM,M(IAMAT6),M(IAB4),M(IAB4))
      GOTO 12
C
C     RETOUR EVENTUEL AUX D.L. INITIAUX
C     ---------------------------------
   10 IF(NCLRL.LE.0) GOTO 12
      CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,NZBDCL,22,NCBDCL,ICBDCL)
      NOE1 = M(IAB2+6)+1
      ND   = M(IAB2+8)
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
      IF(NTYB.GE.5) GOTO 7
      CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB4),NZBDCL(2))
      GOTO 12
    7 CALL RADLID(M,M,M,NFBDCL,NCLRL,NDSM,M(IAB4),NZBDCL(2))
C
C       SAUVEGARDE DE LA S.D.S. B
C       -------------------------
   12 CALL SDSAUV(M,'B   ',NFBS,NIBS,NZB,16,NCBS,ICBS,I)
      IF(NFBS.LE.0) GOTO 5
      WRITE (NFBS) LE,(M(IAB4-1+I),I=1,LE)
    5 CONTINUE
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE SIMPGC : ',20A4/1X,78('&'),/)          #GB
C 110 FORMAT(' STOP PARAMETER                   (EPS) : ',G13.6/        #GB
C    +       ' NAME OF INITIALISATION ARRAY           : ',A4/           #GB
C    +       ' NUMBER OF LINEAR COMBINATIONS  (NCLRL) : ',I6/           #GB
C    +       ' I.D.S. BDCL        (NFBDCL AND NIBDCL) : ',2I6,/,        #GB
C    +       ' I.D.S. B           (NFBE   AND NIBE  ) : ',2I6,/,        #GB
C    +       ' I.D.S. AMAT        (NFAMAT AND NIAMAT) : ',2I6,/,        #GB
C    +       ' O.D.S. B           (NFBS   AND NIBS  ) : ',2I6,/)        #GB
C 120 FORMAT(/' %% ERROR SIMPGC : ONE OF THE DS HAS A NEGATIVE FILE ')  #GB
C 130 FORMAT(/' %% ERROR SIMPGC : TYPE OF AMAT : ',I6,                  #GB
C    +        ' TYPE OF B : ',I6/' THESE VALUES DIFFER ')               #GB
C 140 FORMAT(/' %% ERROR SIMPGC : ARRAY : ',A4,' IS TYPE : ',           #GB
C    +I6,' INSTEAD OF : ',I6/                                           #GB
C    +' ITS NUMBER OF WORDS IS : ',I10,' INSTEAD OF : ',I10)            #GB
C 150 FORMAT(1X,78('&')/' END OF MODULE SIMPGC ',/,1X,78('&'))          #GB
C 160 FORMAT(/' INITIALISATION OF C.G. TO ZERO '/)                      #GB
C1234 FORMAT(' ** RESOLUTION EXECUTION TIME ',T45,D15.6,' S **')        #GB
                                                                        #F
  100 FORMAT(1X,78('&')/' MODULE SIMPGC : ',20A4/1X,78('&'),/)          #F
  110 FORMAT(' PARAMETRE D''ARRET                (EPS) : ',G13.6/       #F
     +       ' NOM DU TABLEAU D''INITIALISATION        : ',A4/          #F
     +       ' NOMBRE DE COMBINAISON LINEAIRE (NCLRL) : ',I6/           #F
     +       ' S.D.E. BDCL         (NFBDCL ET NIBDCL) : ',2I6,/,        #F
     +       ' S.D.E. B            (NFBE   ET NIBE  ) : ',2I6,/,        #F
     +       ' S.D.E. AMAT         (NFAMAT ET NIAMAT) : ',2I6,/,        #F
     +       ' S.D.S. B            (NFBS   ET NIBS  ) : ',2I6,/)        #F
  120 FORMAT(/' %% ERREUR SIMPGC : UNE DES SD A UN FICHIER NEGATIF ')   #F
  130 FORMAT(/' %% ERREUR SIMPGC : TYPE DE AMAT : ',I6,                 #F
     +        ' TYPE DE B : ',I6/' CES VALEURS SONT DIFFERENTES ')      #F
  140 FORMAT(/' %% ERREUR SIMPGC : LE TABLEAU : ',A4,' EST DE TYPE : ', #F
     +I6,' AU LIEU DE : ',I6/                                           #F
     +' SON NOMBRE DE MOTS EST : ',I10,' AU LIEU DE : ',I10)            #F
  150 FORMAT(1X,78('&')/' FIN DU MODULE SIMPGC ',/,1X,78('&'))          #F
  160 FORMAT(/' INITIALISATION DU G.C. A ZERO '/)                       #F
 1234 FORMAT(' ** TEMPS CALCUL RESOLUTION ',T45,D15.6,' S **')          #F
C
      END
