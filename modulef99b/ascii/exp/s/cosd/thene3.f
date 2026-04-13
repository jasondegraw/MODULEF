      SUBROUTINE THENE3(M,ELEM,IAMAIL,NE,NCACAR,NCOPNP,NOPFI,NDIM,
     +           NFMAIL,NOTEL,LNOTEL,ETRE,COO4,NAR,X,NCEL,NCTE,IAPTAA,
     +           IATYEL, LOTA,NTYELM,NTY,IEMILI,IEFORC,IABD,NPROV,
     +           NTYPE,NZMILI,NZFORC,FORCE,MILIEU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  BOUCLE SUR LES ELEMENTS ==> MASSE DE DIRAC
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  ---------------
C  M        : SUPER TABLEAU DE TRAVAIL
C  ELEM     : TABLEAU MAIL DE LA SD MAIL
C  NCACAR   : 1 LES POINTS ONT D'AUTRES CARACTERISTIQUES 
C               QUE LEURS COORDONNEES
C             0 SINON
C  NCOPNP   : 1 SI NOEUDS ET POINTS COINCIDENT PARTOUT , 0 SINON
C  NOPFI    : OPTION D'ECRURE SUR FICHIER DE LA SD MAIL
C               0 : LE TABLEAU MAIL EST EN MEMOIRE CENTRALE
C               1 : POUR CHAQUE ELEMENT ON RELIT SUR FICHIER 
C                   LE TABLEAU MAIL
C  NDIM     : DIMENSION DE L ESPACE
C  NOTEL    : TABLEAU DES NUMEROS D'OPTION (ISOTROPE ...)
C  LNOTEL   : LONGUEUR DU TABLEAU NOTEL
C  ETRE     : TABLEAU AUXILIAIRE.CONTIENT DES POINTEURS SUR LES TABLEAUX
C             DE MILI ET/OU FORC QUI DECRIVENT LES CONSTANTES DES
C             MATERIAUX PAR ELEMENT
C  COO4     : COORDONNEES DES POINTS
C  NAR      : TABLEAU DES ARETES
C  X        : TABLEAU DES COORDONNEES
C  NCEL,NCTE : TABLEAUX (DONT LES 3 PREMIERS
C                              SONT DONNES PAR LEURS ADRESSE DANS M)
C                              DE MAIL,DECRIVENT LES TYPES D ELEMENT
C  IAPTAA   : TABLEAU MAII DE LA SD MAIL
C  IATYEL   : TABLEAU MAIJ DE LA SD MAIL
C  LOTA     :TABLEAU QUI INDIQUE LES NOMS,ADRESSES,NOMBRE DE MOTS DES
C            TABLEAUX DECRIVANT LES MATERIAUX
C  NTYELM   : NOMBRE DE TYPES D ELEMENTS
C  NTY      : TYPE DES TABLEAUX : 2 : REEL SIMPLE PRECISION , 5 : D.P
C  IEMILI   : 1 SI LA S.D. MILI EXISTE, 0 SINON
C  IEFORC   : 1 SI LA S.D. MILI EXISTE, 0 SINON
C  IABD     : ADRESSE DU TABLEAU CONTENANT LES MASSES DE DIRAC
C  NPROV    : 1 THERMIQUE
C             2 ELASTICITE
C             4 ELASTICITE AVEC PARTIE IMAGINAIRE    
C  NTYPE    : TYPE DE L'ELEMENT (2 SIMPLE, 5 DOUBLE)
C  NZFORC   : TABLEAU % DECRIVANT LA SD FORC (SANS LA 1ERE VALEUR)
C  NZMILI   : TABLEAU % DECRIVANT LA SD MILI (SANS LA 1ERE VALEUR)
C  FORCE, MILIEU 
C               : SOUS-PROGRAMMES DECRIVANT LES DONNEES
C ....................................................................
C  PROGRAMMEUR : MARINA VIDRASCU    ****  INRIA *****
C                                   MODIFIE 1990
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58 
C .....................................................................
      INTEGER ETRE,ELEM
      DIMENSION ELEM(*),ETRE(*),M(*),LOTA(12,*),NAR(*),
     +          X(*),MMFR(4),NCTE(4,*),NOTEL(LNOTEL),NCEL(NTYELM),
     +          COO4(NDIM,*),NZMILI(3,0:10),NZFORC(3,0:10)
      EXTERNAL FORCE,MILIEU
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
C
      NN1    = 7
      IF(NCACAR .EQ. 0) NN1 = 6
C
      CALL TYPMOT(NTY,NBREMO)
      IF ( IEFORC .NE. 0) NDSM = M(NZFORC(2,2)+8)
      IA      = 0
      IAREF   = 0
C     *******************************************************
C     *                                                     *
C     *               BOUCLE SUR LES ELEMENTS               *
C     *                                                     *
C     *******************************************************
C   
      DO  19  I=1,NE
C
C         LECTURE DU TABLEAU MAIL DE L'ELEMENT COURANT
          IF ( NOPFI .NE. 0 ) THEN
             IA = 0
             READ(NFMAIL) LE,(ELEM(K),K=1,LE)
          END IF
          IAN    = IAMAIL + IA
          IAREF  = IA
          NEL    = ELEM(IA+1)
          NTYE   = ELEM(IA+2)
          NFRON  = ELEM(IA+3)
          NDSDE  = ELEM(IA+4)
C          NTALIR = ELEM(IA+5)
          NNO    = ELEM(IA+NN1)
          NCODE   = NCEL(NTYE)
          MMFR(1) = 1
          MMFR(2) = MAX(NBFACE(NCODE),1)
          MMFR(3) = NBARET(NCODE)
          MMFR(4) = NBSOME(NCODE)
          MFR     = NBSOME(NCODE)+NBARET(NCODE)+NBFACE(NCODE)
C
C                  INITIALISATION DU TABLEAU NOTEL
C                  -------------------------------
          LNOT = MFR
          DO 1 J=1,LNOT
             NOTEL(J) = 0
    1     CONTINUE
C
C                  MISE A ZERO DES NUMEROS DES FRONTIERES
C                  -------------------------------------
          DO 4 J=1,MFR
              NAR(J) = 0
    4     CONTINUE
C
C         RECUPERATION DES COORDONNEES DES SOMMETS
C         ----------------------------------------
C
C         DISTINGUER LE CAS OU NOEUDS ET POINTS COINCIDENT PARTOUT
C
          IA  = IA  + NN1
          IF (NCOPNP .NE. 1) IA = IA + NNO + 1
          NPO = ELEM(IA) 
          DO 3 K=1,NPO
             DO 2 KK=1,NDIM
               X(NPO*(KK-1)+K) = COO4(KK,ELEM(IA+K))
    2        CONTINUE
    3     CONTINUE
          IA  = IA + NPO 
          IF ( NFRON .NE. 0 ) THEN
C           L'ELEMENT EST FRONTALIER,TROUVER LES NUMEROS DE FRONTIERE
            NIN  = 5
            CALL CARET1(M,ELEM(IA+1),NDIM,NIN,NAR,NBAR,NCODE,MOT,1,1)
            IA   = IA + MOT
          END IF 
C
C         REMNEWR LES TABLEAUX DES CONSTANTES DU MATERIAU
C         ------------------------------------------------
C         MISE A ZERO DE TOUS LES TABLEAUX POIN
C
          NCOL = NTYELM + 1
          DO 10 K=4,12,4
             IAD = LOTA(K,NCOL)
             IF ( IAD .EQ. 0 ) GO TO 10
                L = LOTA(K,NTYE) * MMFR(4)
                DO 9 KK=1,L
                   M(IAD+KK-1) = 0
    9           CONTINUE
   10     CONTINUE
C
C         REMNEWSSAGE DES TABLEAUX
          LSUP = 1
C         ---------------------------
C         -----   LES MATRICES  -----
C         ---------------------------
          INOTEL = 1
          IF ( IEMILI .EQ. 0 ) GO TO 18
          NPRO   = 1
          IAPRO  = NZMILI(2,2)
C
C         LES POINTS
C         ----------
          IADR  = NZMILI(2,6)
          IADR1 = NZMILI(2,10)
          NBGR  = M(NZMILI(2,2)+3)
          NBGR1 = M(NZMILI(2,2)+7)
          IAD1  = LOTA(4,NCOL)
          L     = LOTA(4,NTYE) + LOTA(8,NTYE)
          IAD2  = NBFACE(NCODE) + NBARET(NCODE)
          NNART = NBSOME(NCODE)
          N1    = 8
          GO TO 25
C
C         -----------------------------------
C         -----   LES SECONDS MEMBRES   -----
C         -----------------------------------
   17     CONTINUE
          INOTEL = INOTEL + NBSOME(NCODE)
   18     CONTINUE
          IF (NPROV.EQ.1) THEN
              NPRO = 4
          ELSE IF (NPROV.EQ.2 .OR. NPROV.EQ.4) THEN
              NPRO = 6
          ELSE
              CALL ARRET(88)
          END IF
          IAPRO  = NZFORC(2,2)
C
C         LES POINTS
C         ----------
          IADR  = NZFORC(2,6)
          IADR1 = NZFORC(2,10)
          NBGR  = M(NZFORC(2,2)+3)
          NBGR1 = M(NZFORC(2,2)+7)
          IAD1  = LOTA(12,NCOL)
          L     = LOTA(12,NTYE)
          IAD2  = NBFACE(NCODE)+NBARET(NCODE)
          NNART = NBSOME(NCODE)
          N1     = 8
   25     I1     = 0
           CALL REMNE2(M,M(IADR),M(IAD1),M(IAD1),L,0,NDSDE,NPRO,
     +                NOTEL(INOTEL),X,NDIM,NPO,I1,IAN,NBGR,
     +                NAR(IAD2+1),NNART,NTYPE,LSUP,FORCE,MILIEU)
C
C         PAR ELEMENT
C
          IF ( NBGR1 .NE. 0 ) THEN
              I1     = 0
              CALL REMNE1(M,M(IADR1),NEL,ETRE,NPRO,N1,NOTEL(INOTEL),
     +                    M(IAD1),M(IAD1),L,0,M(IAPRO),X,NDIM,NPO,I1,
     +                    IAN,NBGR1,NAR(IAD2+1),NNART,NTYPE,LSUP,
     +                    FORCE,MILIEU)
          END IF
C 
         IF ( NPRO .EQ. 1) GO TO 17
          IADE  = 0
          DO 27 NUMREF =1,NNART 
            IF (NAR(IAD2 + NUMREF) .NE. 0) THEN
               NONOE = ELEM( IAREF  + NN1 + NUMREF)
               NDUN  = NDL(NONOE) * NBREMO*NDSM + IABD 
               CALL TRTATA(M(IAD1+IADE),M(NDUN),L)
            END IF
            IADE  = IADE + L
   27     CONTINUE
   19 CONTINUE 
      END 
