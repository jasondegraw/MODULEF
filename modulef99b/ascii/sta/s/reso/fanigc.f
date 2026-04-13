       SUBROUTINE  FANIGC(M,NIVEAU,NFACTO,NFAMAT,NIAMAT,
     S                      NFAMAC,NIAMAC,NBPIVO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :    FACTORISATION INCOMPLETE PAR NIVEAU D'UNE
C   -----    MATRICE STOCKEE SUIVANT LA S.D.E. AMAT
C            (SEULS LES COEFFICIENTS NON NULS SONT STOCKES)
C
C   PARAMETRES D'ENTREE :
C   ---------------------
C   M      : SUPER-TABLEAU DE TRAVAIL
C   NIVEAU : NIVEAU DE LA FACTORISATION
C   NFACTO : TYPE DE FACTORISATION
C   NFAMAT : NO FICHIER DE LA S.D.E. AMAT (>=0)
C   NIAMAT : NO NIVEAU  DE LA S.D.E. AMAT
C
C   PARAMETRES DE SORTIE :
C   ----------------------
C   NFAMAC : NO FICHIER DE LA S.D.E. AMAC (>=0)
C   NIAMAC : NO NIVEAU  DE LA S.D.E. AMAC
C   NBPIVO : NB DE PIVOTS TROP PETITS
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : P.JOLY  LABORATOIRE D'ANALYSE NUMERIQUE  PARIS 6
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 CHAR4,KINFO*80,NX*80,NUMALP*1,NAMAT7*4
      DIMENSION M(*),NZAMAT(22)
      DOUBLE PRECISION DEBUT,FIN,TEMPS,DINFO
C
C
C     IMPRESSION DU TITRE ET DES PARAMETRES D APPEL
C     ---------------------------------------------
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      NX     = KINFO('TITRE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NX
      IF ( IMPRE .GT. 2 ) THEN
        IF ( NFACTO .EQ. 1 ) THEN
          WRITE (IMPRIM,110) NFACTO,NFAMAT,NIAMAT,NFAMAC,NIAMAC,NIVEAU
        ELSE
          WRITE (IMPRIM,115) NFACTO,NFAMAT,NIAMAT,NFAMAC,NIAMAC,NIVEAU
        END IF
      END IF
C
      IF (NFAMAT.LT.0 .OR. NFAMAC.LT.0 ) THEN
         WRITE (IMPRIM,120)
         CALL TILT
      END IF
C
      IF (NIAMAT.EQ. NIAMAC ) THEN
         WRITE (IMPRIM,125)
         CALL TILT
      END IF
C
C     MISE EN MC DE LA SDE AMAT
C     -------------------------
C
      CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,NZAMAT,22,NCAMAT,ICAMAT)
      IAMAT2 = M(ICAMAT+8)
      IAMAT3 = M(ICAMAT+11)
      IMAT4  = M(ICAMAT+14)
      LMAT4  = M(ICAMAT+15)
      IMAT5  = M(ICAMAT+17)
      LMAT5  = M(ICAMAT+18)
      IMAT6  = M(ICAMAT+20)
      IF(NFAMAT.GT.0) READ(NFAMAT) LE,(M(IMAT6-1+I),I=1,LE)
      NTYTA  =M(IAMAT2+1)
      CALL TYPMOT(NTYTA,NBREMO)
      NCODSA = M(IAMAT2+5)
      NTDL   = M(IAMAT3+1)
C
C     ADRESSAGE DE LA S.D.S. AMAT
C     ...........................
C
      CALL COPISD(M,'AMAT',5,NIAMAT,NCAMAT,ICAMAT,NIAMAC,NCAMAC,ICAMAC)
C     INITIALISATION DE NZAMAT
      CALL INICSD(M,'AMAT',NIAMAC,NZAMAT,22,NCAMAC,ICAMAC)
C                    
C     CALCUL DE LA PLACE MEMOIRE DISPONIBLE
      CALL MAXTAM(M,IAMAX,LMAX)   
      LMAX = LMAX - LMAT4
      MAMAT5 = LMAX / ( NBREMO+5 )
      IAMAT4 = NZAMAT(15)
C
C     ADRESSAGE DU TABLEAU AMAT5
C     --------------------------
C
      CALL READRE(1,CHAR4(NZAMAT(17)),IAMAT5,MAMAT5,M,I)
      NZAMAT(18) = IAMAT5
C
C     ADRESSAGE DU TABLEAU AMAT6
C     --------------------------
C
      CALL READRE(NTYTA,CHAR4(NZAMAT(20)),IAMAT6,MAMAT5*NBREMO,M,I)
      NZAMAT(21) = IAMAT6
C
C     ADRESSAGE D'UN TABLEAU AUXILIAIRE AMAT7
C     ---------------------------------------
C
      NAMAT7 = 'AM'//NUMALP(NIAMAC)//'7'
      CALL READRE(1,NAMAT7,IAMAT7,LMAT4,M,I)
C
C     ADRESSAGE DES TABLEAUX AUXILIAIRES
C     ----------------------------------
C
      LAUX   = LMAT5*4
      CALL READRE(1,':AUX',IAUX,LAUX,M,I)
      IAUX1  = IAUX
      IAUX2  = IAUX1+LMAT5*2
C
C     CALCUL DES POINTEURS DU PRECONDITIONNEMENT
C     ------------------------------------------
C
      CALL CALPNT(NTDL,NIVEAU,MAMAT5,NCODSA,M(IMAT4),M(IMAT5),M(IAMAT4)
     S            ,M(IAMAT5),M(IAUX1),M(IAMAT7),M(IAMAT6),M(IAUX2))
C
C     DESTRUCTION DES TABLEAUX AUXILIAIRES
C     ------------------------------------
C
      CALL TUER(':AUX',M)
C
C     MISE A JOUR DES LONGUEURS DES TABLEAUX
C     --------------------------------------
C
      NZAMAT(19) = M(IAMAT4+NTDL)
      CALL AJUSTE(M,CHAR4(NZAMAT(17)),NZAMAT(19))
C
      NZAMAT(22) = NZAMAT(19)*NBREMO
      CALL AJUSTE(M,CHAR4(NZAMAT(20)),NZAMAT(22))
C
C     INITIALISATION DE LA MATRICE DE PRECONDITIONNEMENT
C     --------------------------------------------------
C     DANS DES CAS PARTICULIERS SIGMA > 1. (POUR STABILITE)
      SIGMA = 1.
      IF (NTYTA .EQ. 2) THEN
         CALL INPRER(NTDL,SIGMA,M(IMAT4),M(IMAT5),M(IMAT6),
     S               M(ICAMAT+18),M(IAMAT4),M(IAMAT5),M(IAMAT6),
     S               NZAMAT(19))
      ELSE
         CALL INPRED(NTDL,SIGMA,M(IMAT4),M(IMAT5),M(IMAT6),
     S               M(ICAMAT+18),M(IAMAT4),M(IAMAT5),M(IAMAT6),
     S               NZAMAT(19))
      END IF
C
C     CALCUL DE LA MATRICE DE PRECONDITIONNEMENT
C     ------------------------------------------
C
      IF (NFACTO.EQ.1) THEN
C        FACTORISATION DE CHOLESKY INCOMPLETE
C        ------------------------------------
         IF(NTYTA.EQ.2) THEN
            DEBUT = DINFO('CPU')
            CALL CHIN1R(NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),M(IAMAT6),
     S                  NBPIVO)
            FIN = DINFO('CPU')
         ELSE
            DEBUT = DINFO('CPU')
            CALL CHIN1D(NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),M(IAMAT6),
     S                  NBPIVO)
            FIN = DINFO('CPU')
         END IF
      ELSE
C        FACTORISATION DE CROUT INCOMPLETE
C        ---------------------------------
         IF(NTYTA.EQ.2) THEN
            DEBUT = DINFO('CPU')
            CALL CRIN1R(NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),M(IAMAT6),
     S                  NBPIVO)
            FIN = DINFO('CPU')
         ELSE
            DEBUT = DINFO('CPU')
            CALL CRIN1D(NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),M(IAMAT6),
     S                  NBPIVO)
            FIN = DINFO('CPU')
         END IF
      END IF
      TEMPS=FIN-DEBUT
      IF (IMPRE .GT. 3)WRITE (IMPRIM,160) NTDL,NIVEAU,LMAT5,
     S                    M(ICAMAT+21),NZAMAT(19),NZAMAT(22)
      IF (IMPRE .GT. 1) WRITE(IMPRIM,170) TEMPS
C
C     DESTRUCTION DES TABLEAUX AUXILAIRES
C     -----------------------------------
C
      CALL TUER(NAMAT7,M)
C
C     SAUVEGARDE DE LA S.D.S. AMAT
C     ............................
C
      M(NZAMAT(3)+30) = MAX0(3,M(NZAMAT(3)+30)+1)
      M(NZAMAT(9)+2)  = NZAMAT(19)
      M(NZAMAT(9)+3)  = NZAMAT(19)+NZAMAT(22)
      M(NZAMAT(9)+ 9) = NFACTO
      CALL SDSAUV(M,'AMAT',NFAMAC,NIAMAC,NZAMAT,22,NCAMAC,ICAMAC,I)
      IF (NFAMAC.NE.0)
     S   WRITE (NFAMAC) NZAMAT(22),(M(IAMAT6-1+I),I=1,NZAMAT(22))
C
      WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE FANIGC : ',20A4)                       #GB
C 110 FORMAT(' CHOLESKY INCOMPLETE FACTORISATION      : ',I6/           #GB
C    +       ' INPUT D.S. AMAT    (NFAMAT AND NIAMAT) : ',2I6,/,        #GB
C    +       ' OUTPUT D.S. AMAT   (NFAMAT AND NIAMAT) : ',2I6,/,        #GB
C    +       ' LEVEL OF FILL-IN                       : ',I6)           #GB
C 115 FORMAT(' CROUT INCOMPLETE FACTORISATION         : ',I6/           #GB
C    +       ' INPUT D.S. AMAT    (NFAMAT AND NIAMAT) : ',2I6,/,        #GB
C    +       ' OUTPUT D.S. AMAT   (NFAMAT AND NIAMAT) : ',2I6/          #GB
C    +       ' LEVEL OF FILL-IN                       : ',I6)           #GB
C 120 FORMAT(/' %% ERROR FANIGC : ONE OF THE D.S. HAS A NEGATIVE FILE ')#GB
C 125 FORMAT(/' %% ERROR FANIGC : LEVEL OF THE INPUT D.S. AMAT AND ',   #GB
C    +          'THE OUTPUT D.S. AMAT IS THE SAME')                     #GB
C 150 FORMAT(' END OF MODULE FANIGC ',/,1X,78('&'))                     #GB
C 130 FORMAT(/' %% ERROR FANIGC : THERE ARE ',I5,' PAGES OF MATRIX      #GB
C    + A ON NFAMAE=',I6,' INSTEAD OF 1 ')                               #GB
C 160 FORMAT(' ** NUMBER OF UNKNOWNS',T45,I15,'             **',/,      #GB
C    S       ' ** LEVEL OF FACTORISATION',T45,I15,'         **',/,      #GB
C    S       ' ** LENGTH OF ARRAY AMAT5',T45,I15,'          **',/,      #GB
C    S       ' ** LENGTH OF ARRAY AMAT6',T45,I15,'          **',/,      #GB
C    S       ' ** LENGTH OF ARRAY AMAC5',T45,I15,'          **',/,      #GB
C    S       ' ** LENGTH OF ARRAY AMAC6',T45,I15,'          **')        #GB
C 170 FORMAT(' **  FACTORISATION CPU TIME',T45,D15.6,' SECONDS  **')    #GB
C
  100 FORMAT(1X,78('&')/' MODULE FANIGC : ',20A4)                       #F
  110 FORMAT(' FACTORISATION INCOMPLETE DE CHOLESKY   : ',I6/           #F
     +       ' S.D.E. AMAT         (NFAMAT ET NIAMAT) : ',2I6,/,        #F
     +       ' S.D.S. AMAT         (NFAMAT ET NIAMAT) : ',2I6,/,        #F
     +       ' NIVEAU DE REMPLISSAGE                  : ',I6)           #F
  115 FORMAT(' FACTORISATION INCOMPLETE DE CROUT      : ',I6/           #F
     +       ' S.D.E. AMAT         (NFAMAT ET NIAMAT) : ',2I6,/,        #F
     +       ' S.D.S. AMAT         (NFAMAT ET NIAMAT) : ',2I6/          #F
     +       ' NIVEAU DE REMPLISSAGE                  : ',I6)           #F
  120 FORMAT(/' %% ERREUR FANIGC : UNE DES SD A UN FICHIER NEGATIF ')   #F
  125 FORMAT(/' %% ERREUR FANIGC : LES S.D. D''ENTREES ET SORTIE SONT ',#F
     +        'DE MEME NIVEAU')                                         #F
  150 FORMAT(' FIN DU MODULE FANIGC ',/,1X,78('&'))                     #F
  130 FORMAT(/' %% ERREUR FANIGC : IL Y A ',I5,' PAGES DE LA MATRICE    #F
     + A SUR NFAMAE=',I6,' AU LIEU DE 1 ')                              #F
  160 FORMAT(' ** NOMBRE D''INCONNUES',T45,I15,'          **',/,        #F
     S       ' ** NIVEAU DE FACTORISATION',T45,I15,'          **',/,    #F
     S       ' ** LONGUEUR DU TABLEAU AMAT5',T45,I15,'          **',/,  #F
     S       ' ** LONGUEUR DU TABLEAU AMAT6',T45,I15,'          **',/,  #F
     S       ' ** LONGUEUR DU TABLEAU AMAC5',T45,I15,'          **',/,  #F
     S       ' ** LONGUEUR DU TABLEAU AMAC6',T45,I15,'          **')    #F
  170 FORMAT(' ** TEMPS CALCUL FACTORISATION',T45,D15.6,' SECONDES **') #F
C
      END
