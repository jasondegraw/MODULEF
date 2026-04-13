      SUBROUTINE THEAM1(M,NFMAIL,ELEM,IAMAIL,NCACAR,
     +           NFTAE,NCOPNP,NDIM, NE,
     +           NOTEL,LNOTEL,ETRE,COO4,IOPT,NAR,LNAR,X,NCEL,NCTE,
     +           ITA,TAE6,LOTA,NTYELM,NTY,NL,L1,L2,LCPT,NPROV,NFPOBA,
     +           IEMILI,IEFORC,NTHELA,DUDT,DIRECT,NEB0,NZB0,  
     +           AXENOD,LXNOD,
     +           NZFORC,NZMILI,NZTAE,NC,LVECT,NCOUL,ICOUL,TRAV,LTRAV,
     +           IAL,IANDLI,IANODL,IANDT,IALIG,IACOL,IACOEF,KI,
     +           IAAMA4,IAAMA5,IAAMA6,LAMA5,NTDL,NCODSA,NZB,
     +           ONMASS,ONRAID,ONSECM,ENERGY,LOI,FORCE,MILIEU)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES TABLEAUX  ELEMENTAIRES PAR ELEMENT ET ASSEMBLAGE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  ---------------
C  M        : SUPER TABLEAU DE TRAVAIL
C  ELEM     : TABLEAU QUI DECRIT L ELEMENT COURANT DANS LA SD MAIL
C  IAMAIL   : EN ENTREE   (ADRESSE -1) DU TABLEAU MAIL DE LA SD MAIL
C             
C  NCACAR   : 1 LES POINTS ONT D'AUTRES CARACTERISTIQUES 
C               QUE LEURS COORDONNEES
C             0 SINON
C  NFTAE    : NUMERO DE SUPPORT DE LA SD TAE
C  NCOPNP   : 1 SI NOEUDS ET POINTS COINCIDENT PARTOUT , 0 SINON
C  NDIM     : DIMENSION DE L ESPACE
C  NE       : NOMBRE D'ELEMENTS
C  NOTEL    : TABLEAU DES NUMEROS D'OPTION (ISOTROPE ...)
C  LNOTEL   : LONGUEUR DU TABLEAU NOTEL
C  ETRE     : TABLEAU AUXILIAIRE.CONTIENT DES POINTEURS SUR LES TABLEAUX
C             DE MILI ET/OU FORC QUI DECRIVENT LES CONSTANTES DES
C             MATERIAUX PAR ELEMENT
C  COO4     : TABLEAU CONTENANT LES COORDONNEES DES POINTS
C  IOPT     : OPTION DE CALCUL
C             IOPT(1) = 0 PAS DE MATRICE DE MASSE , 1 SINON
C             IOPT(2) = 0 PAS DE MATRICE DE RAIDEUR , 1 SINON
C             IOPT(3) = 0 PAS DE SECOND MEMBRE , NDSM SINON
C             IOPT(4) = 0 PAS DE CONTRAINTES (FLUX) , 1 SINON
C  NAR      : TABLEAU DES ARETES
C  LNAR     : LONGUEUR DU TABLEAU NAR
C  X        : TABLEAU DES COORDONNEES
C  NCEL,NCTE : TABLEAUX DE MAIL,DECRIVENT LES TYPES D ELEMENTS
C  ITA      : TABLEAU AUXILIAIRE,PERMET DE CALCULER LES COMBINAISONS
C             LINEAIRES MASSE,RAIDEUR
C  TAE6     : TABLEAU DES MATRICES ELEMENTAIRES (OU SECONDS MEMBRES)
C  LOTA     :TABLEAU QUI INDIQUE LES NOMS,ADRESSES,NOMBRE DE MOTS DES
C            TABLEAUX DECRIVANT LES MATERIAUX
C  NTYELM   : NOMBRE DE TYPES D ELEMENTS
C  NTY      : TYPE DES TABLEAUX : 2 : REEL SIMPLE PRECISION , 5 : D.P
C  NL       : NOMBRE DE COMBINAISONS LINEAIRES MASSE-RAIDEUR , 0 SINON
C  L1,L2    : TABLEAUX DE DIMENSION NL CONTENANT LES FACTEURS DES
C             COMBINAISONS LINEAIRES ( L1*MASSE + L2*RAIDEUR )
C  LCPT     : COMPTEUR,PAR TYPE D ELEMENT.(LE I-EME ELEMENT,DE TYPE NTYE
C             EST LE LCPT(NTYE)-EME ELEMENT DE CE TYPE RENCONTRE)
C  NPROV    : PROVENANCE DU PROBLEME
C               1 THERMIQUE
C               2 ELASTIQUE
C               3 FLUIDE
C  NFPOBA   : NUMERO DE SUPPORT DU FICHIER POBA CELUI-CI LES VALEURS DES
C             FONCTIONS DE BASE AUX POINTS D INTEGRATION
C  IEMILI   : 1 SI LA S.D. MILI EXISTE, 0 SINON
C  IEFORC   : 1 SI LA S.D. MILI EXISTE, 0 SINON
C  NTHELA   : INDICATEUR POUR LA THERMO-ELASTICITE
C                  0 PAS DE TRAITEMENT THERMO-ELASTIQUE
C                  1 THERMIQUE + DEFORMATIONS INITIALES
C                  2 ELASTICITE + CONTRIBUTION THERMIQUE
C                  3 ELAS + THER + CONTRAINTES INITIALES
C                  4 ELASTICITE + CONTRAINTES INITIALES
C  DUDT     : TABLEAU DES DEFORMATIONS INITIALES PAR ELEMENT
C  DIRECT   : TABLEAU CONTENANT DES INFOS SUR LA S.D. B
C                - NFB     : NUMERO D'UNITE LOGIQUE DE LA S.D. B        
C                - NTYB    : TYPE DU TABLEAU B
C                - IAMP    : ADRESSE DU TABLEAU DES NO LOCAUX DES D.L
C                          DANS L ORDRE CROISSANT 
C                - IADLPN  : ADRESSE DU TABLEAU CONTENANT LES POINTEURS
C                          DU NO DU D.L AVANT CHAQUE NOEUD DE L ELEMENT 
C                - LPAGE   : NOMBRE DE MOTS D UNE PAGE
C                - IANPAG  : ADRESSE DES NOMS DES PAGES EN M.C
C                      IANPAG + NBMAPA : ADRESSE DES ADRESSES DES PAGES
C                      IANPAG + NBMAPA*2 : NOS M.S DES PAGES EN M.C
C                - NBMAPA  : NBRE MAX DE PAGES EN M.C DE LA S.D PAGINEE
C                          (1-ERS TABLEAUX EXCEPTES)
C                          ATTENTION : CETTE VALEUR DOIT ETRE COMPRISE 
C                          ENTRE 1 ET 35 SOUS PEINE DE MODIFIER SA 
C                          VALEUR
C                - N       : NOMBRE DE PAGES DE B ACTUELLEMENT EN M.C
C  NEB0     : NOMBRE D'ENREGISTREMENTS DE LA S.D. B DEJA LUS SUR DISQUE
C  NZB0     : TABLEAU % DECRIVANT LA SD B0 (SANS LA 1ERE VALEUR)
C  AXENOD   : TABLEAU DES AXES NODAUX
C  LXNOD    : NBRE DE MOTS DU TABLEAU AXNOD
C  NZFORC   : TABLEAU % DECRIVANT LA SD FORC (SANS LA 1ERE VALEUR)
C  NZMILI   : TABLEAU % DECRIVANT LA SD MILI (SANS LA 1ERE VALEUR)
C  NZTAE    : TABLEAU % DECRIVANT LA SD TAE (SANS LA 1ERE VALEUR)
C  NC       : NOMBRE DE COULEURS 
C  LVECT    : LONGUEUR DES VECTEURS
C  NCOUL    : 0 : LE TABLEAU DES COULEURS N'EXISTE PAS DANS TAE
C                 LES PAQUETS SONT TOUS DE LONGUEUR LVECT , SAUF
C                 PEUT-ETRE LE DERNIER
C             1 : LE MAILLAGE EST COLORIE ; RECHERCHE DANS TAE
C                 DE COU,TABLEAU DES COULEURS
C  ICOUL    : TABLEAUX DES COULEURS
C  TRAV     : TABLEAU DE TRAVAIL POUR LE CALCUL DE MATRICES ELEMENTAIRES
C  LTRAV    : LONGUEUR DE CE TABLEAU DE TRAVAIL
C  IAL      : ADRESSE DU TABLEAU DE TRAVAIL :L
C  IANDLI   : ADRESSE DU TABLEAU DE TRAVAIL :NDL
C  IANODL   : ADRESSE DU TABLEAU DE TRAVAIL :NOD
C  IALIG    : ADRESSE DU TABLEAU DE TRAVAIL :ADR
C  IACOL    : ADRESSE DU TABLEAU DE TRAVAIL :
C                ADR (IACOL  = IALIG + LVECT)
C  IACOEF   : ADRESSE DU TABLEAU DE TRAVAIL :
C                ADR (IACOEF = IACOL + LVECT)
C  KI       = 1 SI IPAQUE = 0
C           = 2 SINON
C  IAAMA4   : ADRESSE DU TABLEAU MUA4 DE LA SD MUA DE SORTIE
C  IAAMA5   : ADRESSE DU TABLEAU MUA5 DE LA SD MUA DE SORTIE
C  LAMA5    : LONGUEUR DU TABLEAU MUA5 DE LA SD MUA DE SORTIE 
C  NTDL      NOMBRE TOTAL DE D.L. DE LA S.D. B DE SORTIE
C  NCODSA   : TYPE DE STOCKAGE DE LA MATRICE STOCKEE 
C             DANS LA SD MUA
C  NZB      : TABLEAU % DECRIVANT LA SD B0
C  ON....   : SOUS-PROGRAMME DE CALCUL DES TABLEAUX ELEMENTAIRES
C  ENERGY,LOI
C           :
C  FORCE, MILIEU 
C               : SOUS-PROGRAMMES DECRIVANT LES DONNEES
C
C ....................................................................
C  PROGRAMMEUR : MARINA VIDRASCU    ****  INRIA *****   MODIFIE 1993
C .....................................................................
      EXTERNAL ONMASS,ONRAID,ONSECM,ENERGY,LOI,FORCE,MILIEU
      CHARACTER*4 CHAR4,NOMS
      INTEGER ELEM,ETRE,DIRECT(*)
      REAL ITA
      DOUBLE PRECISION L1,L2,AXENOD
      DIMENSION NZMILI(3,0:10),NZFORC(3,0:10),NZTAE(3,0:6),NZB(3,0:4),
     +          NZB0(3,0:4)
      DIMENSION IOPT(4),ELEM(*),ETRE(*),M(*),L1(*),L2(*),
     +          DUDT(*),TAE6(*),LOTA(12,*),ITA(*),NAR(*),AXENOD(3,3,*),
     +          X(*),MMFR(4),LCPT(*),NCTE(4,NTYELM),NOTEL(*),
     +          COO4(NDIM,*),NCEL(NTYELM),ICOUL(0:NC),TRAV(LTRAV),
     +          INDICE(4,4)
      COMMON/THELA0/NWW(1024)
  100 FORMAT(' MMFR:',5I6)
  101 FORMAT(' NN1=',I1,6(' ELEM(',I1,')=',I2))
  102 FORMAT(6(F15.7,2X))
  103 FORMAT(6(' NAR(',I2,')=',I3,2X))
  104 FORMAT(' DONNEES POUR LA MATRICE DE MASSE       :')
  105 FORMAT(' DONNEES POUR LA MATRICE DE RAIDEUR     :')
  106 FORMAT(' DONNEES POUR LE(S) SECOND(S) MEMBRE(S) :')
  107 FORMAT(/,1X,78('*')/' ELEMENT : ',I6,' TYPE NUMERO : ',I6,' NOMBRE
     + DE NOEUDS : ',I6/' NUMERO DES NOEUDS : ',(T22,10I6))
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      IATAE2 = NZTAE(2,2)
      IATAE4 = NZTAE(2,4)
      IATAE5 = NZTAE(2,5) 
      ND     = M(IATAE2+4)
      NNOMAX = M(IATAE2+3)
C     PARAMETRES FIXES PAR RAPPORT A THERM2
      NOPFI  = 0
C
      NREST  = MOD(NE,LVECT)
      NN1    = 7
      IF(NCACAR .EQ. 0) NN1 = 6
C
      IAB2   = NZB(2,2)
      IAB3   = NZB(2,3)
      IAB4   = NZB(2,4)

      IF ( NTHELA .NE. 0  .AND.  NTHELA .NE. 4 ) THEN
         NOAPAG = 1
         IAB20   = NZB0(2,2)
         IAB30   = NZB0(2,3)
         IAB40   = NZB0(2,4)
      ENDIF
C
C     NBRE: NOMBRE DE TABLEAUX ELEMENTAIRES A IMPRIMER
C           CE NOMBRE EST FONCTION DE IMPRE: 6 10 PREMIERS , > 8 TOUS
      NBRE   = 0
      IF ( IABS(IMPRE) .GE. 6) NBRE = 10
      IF ( IABS(IMPRE) .GE. 8 ) NBRE = 1E+9
      CALL TYPMOT(NTY,NBREMO)
      NTYTA = NTY
      IF ( IEFORC .NE. 0) NDSM = M(NZFORC(2,2)+8)
      NOCAL   = 2
      IA      = 0
C     *******************************************************
C     *                                                     *
C     *               BOUCLE SUR LES ELEMENTS               *
C     *                                                     *
C     *******************************************************
C
      DO  19  II = 1,NC
C
C         INITIALISER LES INDICATEURS DU COMMON THELA0
C         --------------------------------------------
          DO 18 IC=1,10
             NWW(IC) = 0
   18     CONTINUE
C
C         INITIALISATION DU TABLEAU NOTEL
C         -------------------------------
          DO 1 I=1,LNOTEL*LVECT
              NOTEL(I) = 0
    1     CONTINUE
C         MISE A ZERO DES NUMEROS DES FRONTIERES
C         --------------------------------------
          DO 4 I=1,LNAR
             NAR(I) = 0
    4     CONTINUE
C
C         CALCUL DE LSUP
C
          IF (NCOUL .EQ. 0) THEN
            LSUP = LVECT
            IF(II .EQ. NC .AND. NREST .NE.0) LSUP = MIN(NREST,LVECT)
            NPEL = (II-1)*LVECT
          ELSE
             LSUP = ICOUL(II)- ICOUL(II-1)
             NPEL = ICOUL(II-1)
          END IF
          NPEL1=NPEL+1
          DO 191 LV = 1,LSUP
          IF ( NOPFI .NE. 0 ) THEN
             IA = 0
             READ(NFMAIL) LE,(ELEM(K),K=1,LE)
          END IF
          IAN    = IAMAIL + IA
          NEL    = ELEM(IA+1)
          NTYE   = ELEM(IA+2)
          NFRON  = ELEM(IA+3)
          NDSDE  = ELEM(IA+4)
          NTALIR = ELEM(IA+5)
          NNO    = ELEM(IA+NN1)
          DO 1001 I = 1,NNO
             M(IATAE5+(I-1)*LSUP+LV-1) = ELEM(IA+NN1+I)
 1001      CONTINUE
         IF ( NTHELA .NE. 0  .AND.  NTHELA .NE. 4 )
     +          CALL CNDUDT(M,M,M,NNO,ELEM(IA+NN1),
     +                      NDSM,NTY,DIRECT,NEB0,M(IAB40),M(IAB40),
     +                      NOAPAG,M(IAB20+5),M(IAB30),DUDT,DUDT)
C
          NCOD1  = NCTE(4,NTYE)
          LCPT(NTYE) = LCPT(NTYE) + 1
          NCODE   = NCEL(NTYE)
          MMFR(1) = 1
          MMFR(2) = MAX(NBFACE(NCODE),1)
          MMFR(3) = NBARET(NCODE)
          MMFR(4) = NBSOME(NCODE)
          MFR     = NBFACE(NCODE)+ NBARET(NCODE) +NBSOME(NCODE)
          IF (IMPRE .LT. 0  .AND.  NEL .LE. NBRE) THEN
             WRITE (IMPRIM,100) (MMFR(I),I=1,4)
             WRITE (IMPRIM,101) NN1,(I,ELEM(I),I=1,6)
          END IF
          IF( NEL .LE. NBRE ) WRITE (IMPRIM,107) NEL,NTYE,NNO,
     +                         (ELEM(IA+NN1+K),K=1,NNO)
C         RECUPERATION DES COORDONNEES DES SOMMETS
C         ----------------------------------------
C
C         DISTINGUER LE CAS OU NOEUDS ET POINTS COINCIDENT PARTOUT
C
          IA  = IA + NN1
          IF (NCOPNP .NE. 1) IA = IA +NNO +1
          NPO = ELEM(IA)
          DO 3 K=1,NPO
             DO 2 KK=1,NDIM
               X(LSUP*NPO*(KK-1)+LSUP*(K-1)+LV) = COO4(KK,ELEM(IA+K))
    2        CONTINUE
    3     CONTINUE
          IF ( IMPRE .LT. 0  .AND.  NEL .LE. NBRE ) WRITE (IMPRIM,102)
     +        ((X(LSUP*NPO*(J-1)+LSUP*(I-1)+LV),J=1,NDIM),I=1,NPO)
          IA  = IA + NPO
          IF ( NFRON .NE. 0) THEN
C             L'ELEMENT EST FRONTALIER,TROUVER LES NUMEROS DE FRONTIERE
              NIN  = 5
              CALL CARET1(M,ELEM(IA+1),NDIM,NIN,NAR,NBAR,NCODE,MOT,
     +                    LSUP,LV)
              IF(IMPRE .LT. 0 .AND. NEL .LE. NBRE) WRITE (IMPRIM,103)
     +                (I,NAR(LSUP*(I-1)+LV),I=1,MFR)
              IA   = IA + MOT
          END IF
  191     CONTINUE
          IF (IEMILI .NE.0 .OR. IEFORC .NE.0) 
     %    CALL TREMPL(M,IEMILI,IEFORC,NZMILI,NZFORC,LVECT,LSUP,
     %               NTYELM,NTYE,NCODE,LOTA,MMFR,NOTEL,NDSDE,NPRO,
     %               IAN,X,NPO,NDIM,ETRE,NAR,NTY,NPEL,INLOSM,
     %               FORCE,MILIEU)   
          NCOL = NTYELM + 1
          NUTA   = 0
C
C        PREPARATION DE L'ALGORITHME D'ASSEMBLAGE
C        ----------------------------------------
         IF (ND .EQ. 1) THEN
            IADELI = IATAE5
            NDLEL  = NNO
         ELSE
            IANDTX = IANDT + (NTYE-1)*NNOMAX
            NDLEL  = 0
C
C           TOUS LES ELEMENTS D'UN PAQUET ONT LES MEMES CARACTERISTIQUES
C
            DO 33 I=1,NNO
C               NDLEL = NDLEL+NDL(M(IATAE5+I-1)+1)-NDL(M(IATAE5+I-1))
               NDLEL = NDLEL + M(IANDTX+I-1)
  33        CONTINUE
            CALL NOEUDS(LSUP,I,NNO,NDLEL,M(IATAE5),M(IAL),
     &                 M(IANDLI),M(IANODL),NNOMAX,M(IANDTX))
            IADELI = IANODL  
         END IF
C
C     ---------------------------------------------
C     ---    CALCUL DES TABLEAUX ELEMENTAIRES   ---
C     ---------------------------------------------
      IF ( IOPT(1) .NE. 0 ) THEN
C
C        MATRICE DE MASSE
C        ----------------
         IF( IMPRE .GT. 0  .OR.  NPEL1 .GT. NBRE ) GO TO 29
         WRITE (IMPRIM,104)
         DO 28 K=1,4
            L = LOTA(K,NTYE) * MMFR(K)
            IF ( L .EQ. 0 ) GO TO 28
            IADS = LOTA(K,(NTYELM+1))
            NOMS = CHAR4(LOTA(K,(NTYELM+2)))
            LSNB = L / NBREMO
            CALL IMPRIA(NOMS,NTY,1,LSNB,M(IADS),M(IADS),M(IADS),M(IADS))
   28    CONTINUE
   29    CONTINUE
C
C        APPEL DU S.P. POUR LA MATRICE DE MASSE
C        --------------------------------------
         CALL ONMASS(M,NDIM,NOCAL,NOTEL,NOTEL((INLOSM-1)*LSUP+1),
     +               NMMAST,NTYTA,NINDI,NSTOC,X,NDIM,NPO,
     +               M(LOTA(1,NCOL)),LOTA(1,NTYE),M(LOTA(2,NCOL)),
     +               LOTA(2,NTYE),M(LOTA(3,NCOL)),LOTA(3,NTYE),
     +               M(LOTA(4,NCOL)),LOTA(4,NTYE),
     +               M(LOTA(9,NCOL)),LOTA(9,NTYE),M(LOTA(10,NCOL)),
     +               LOTA(10,NTYE),M(LOTA(11,NCOL)),LOTA(11,NTYE),
     +               M(LOTA(12,NCOL)),LOTA(12,NTYE),NAR,IAXELO,NAXELO,
     +               AXELOC,LCPT(NTYE),TAE6,NCOD1,NFPOBA,NDSDE,
     +               ELEM(NN1+1),AXENOD,LXNOD,LSUP,TRAV,
     +               LTRAV,INDICE)
         NUTA = NUTA + 1
         IF ( NSTOC .NE. M(IATAE4+4*(NUTA-1)+3) ) THEN
            CALL REAJUS(NBREMO,M(IATAE4+4*(NUTA-1)),NMMAST,
     +             M(IATAE4+4*(NUTA-1)+3),NSTOC,M(IATAE4+4*(NUTA-1)+2),
     +             NINDI,LL1,LL2,IPLONG)
            CALL PLONGE(IPLONG,TAE6,TAE6,NMMAST,NBREMO,NPROV,LL1,LL2)
         END IF
C
C        === >   IMPRESSION DE LA MATRICE DE MASSE
C             --------------------------------
         NMMAS1 = NMMAST / NBREMO
         INDIC  = 1
         IF ( NPEL1 .LE. NBRE  .AND.  NL .EQ. 0 )
     +      CALL ECRTAE(TAE6,TAE6,TAE6,NMMAS1,NTY,NPEL,NUTA,INDIC,LSUP)
C
C        TRANSFERT SUR FICHIER SI NL = 0
C        SINON TRANSFERT DANS UN TABLEAU DE TRAVAIL POUR CALCUL DE
C        L1*MAT MASSE + L2 * MAT RAIDEUR
C
         IF ( NL .NE. 0 ) THEN
            NUTA = NUTA - 1
            DO 35 K=1,NMMAST
               ITA(K) = TAE6(K)
   35       CONTINUE
C
         END IF
C
      END IF
      IF ( IOPT(2) .NE. 0 ) THEN
C
C        MATRICE DE RAIDEUR
C        ------------------
         IF ( IMPRE .GT. 0  .OR.  NPEL1 .GT. NBRE ) GO TO 42
         WRITE (IMPRIM,105)
         DO 41 K = 5,8
            L    = LOTA(K,NTYE) * MMFR(K-4)
            IF ( L .EQ. 0 ) GO TO 41
            IADS = LOTA(K,(NTYELM+1))
            NOMS = CHAR4(LOTA(K,(NTYELM+2)))
            LSNB = L / NBREMO
            CALL IMPRIA(NOMS,NTY,1,LSNB,M(IADS),M(IADS),M(IADS),M(IADS))
   41    CONTINUE
   42    CONTINUE
C
C        APPEL DU SOUS PROGRAMME  POUR LA MATRICE DE RAIDEUR
C
         CALL ONRAID(M,NDIM,NOCAL,NOTEL,NOTEL((INLOSM-1)*LSUP+1),
     +               NMMAST,NTYTA,NINDI,NSTOC,X,NDIM,NPO,
     +               M(LOTA(5,NCOL)),LOTA(5,NTYE),M(LOTA(6,NCOL)),
     +               LOTA(6,NTYE),M(LOTA(7,NCOL)),LOTA(7,NTYE),
     +               M(LOTA(8,NCOL)),LOTA(8,NTYE),
     +               M(LOTA(9,NCOL)),LOTA(9,NTYE),M(LOTA(10,NCOL)),
     +               LOTA(10,NTYE),M(LOTA(11,NCOL)),LOTA(11,NTYE),
     +               M(LOTA(12,NCOL)),LOTA(12,NTYE),NAR,IAXELO,NAXELO,
     +               AXELOC,LCPT(NTYE),TAE6,NCOD1,NFPOBA,NDSDE,
     +               ELEM(NN1+1),AXENOD,LXNOD,LSUP,TRAV,LTRAV,
     +               INDICE)
         END IF
         NUTA = NUTA + 1
         IF ( NSTOC .NE. M(IATAE4+4*(NUTA-1)+3) ) THEN
            CALL REAJUS(NBREMO,M(IATAE4+4*(NUTA-1)),NMMAST,
     +            M(IATAE4+4*(NUTA-1)+3),NSTOC,M(IATAE4+4*(NUTA-1)+2),
     +            NINDI,LL1,LL2,IPLONG)
             CALL PLONGE(IPLONG,TAE6,TAE6,NMMAST,NBREMO,NPROV,LL1,LL2)
         END IF
C
C        ===> IMPRESSION DE LA MATRICE DE RAIDEUR
C             ------------------------------------
         NMMAS1 = NMMAST / NBREMO
         INDIC  = 1
         IF ( NPEL1 .LE. NBRE  .AND.  NL .EQ. 0 )
     +      CALL ECRTAE(TAE6,TAE6,TAE6,NMMAS1,NTY,NPEL,NUTA,INDIC,LSUP)

C
C        --------------------------
C        --- MATRICE SYMETRIQUE ---
C        --------------------------
C 
         IF (NCODSA .GT. 0) THEN
         IF (NTY .EQ. 2) THEN
            CALL AMSYMR(M(IADELI),NDLEL,LVECT,LSUP,TAE6,
     +                 INDICE(2,KI),M(IAAMA6),M(IAAMA5),LAMA5,M(IAAMA4),
     +                  NTDL,M(IALIG),M(IACOL),M(IACOEF))
         ELSE
            CALL AMSYMD(M(IADELI),NDLEL,LVECT,LSUP,TAE6,
     +                 INDICE(2,KI),M(IAAMA6),M(IAAMA5),LAMA5,M(IAAMA4),
     +                  NTDL,M(IALIG),M(IACOL),M(IACOEF))
         END IF  
         ELSE 
         IF (NTY .EQ. 2) THEN
            CALL AMNSYR(M(IADELI),NDLEL,LVECT,LSUP,TAE6,INDICE(2,KI),
     +                  INDICE(2,KI+1),M(IAAMA6),M(IAAMA5),LAMA5,
     +                  M(IAAMA4),NTDL,M(IALIG),M(IACOL),M(IACOEF))
         ELSE
            CALL AMNSYD(M(IADELI),NDLEL,LVECT,LSUP,TAE6,INDICE(2,KI),
     +                  INDICE(2,KI+1),M(IAAMA6),M(IAAMA5),LAMA5,
     +                  M(IAAMA4),NTDL,M(IALIG),M(IACOL),M(IACOEF))
         END IF
         END IF
      IF ( IOPT(3) .NE. 0 ) THEN
C
C           ----------------------------------------ERREURS_COMPIL
C           ----   SECOND MEMBRE ELEMENTAIRE   -----
C           ----------------------------------------
         IF ( IMPRE .GT. 0  .OR.  NPEL1 .GT. NBRE ) GO TO 58
         WRITE (IMPRIM,106)
         DO 57 K=9,12
            L   = LOTA(K,NTYE) * MMFR(K-8)
            IF ( L .EQ. 0 ) GO TO 57
            IADS = LOTA(K,(NTYELM+1))
            NOMS = CHAR4(LOTA(K,(NTYELM+2)))
            LSNB = L / NBREMO
            CALL IMPRIA(NOMS,NTY,1,LSNB,M(IADS),M(IADS),M(IADS),M(IADS))
   57     CONTINUE
   58     CONTINUE
C
C         APPEL DU SOUS-PROGRAMME  POUR LE SECOND MEMBRE ELEMENTAIRE
C
          CALL ONSECM(M,NDIM,NOCAL,NOTEL((INLOSM-1)*LSUP+1),NOTEL,
     +                NMMAST,NTYTA,NINDI,NSTOC,X,NDIM,NPO,
     +                M(LOTA(9,NCOL)),LOTA(9,NTYE),M(LOTA(10,NCOL)),
     +                LOTA(10,NTYE),M(LOTA(11,NCOL)),LOTA(11,NTYE),
     +                M(LOTA(12,NCOL)),LOTA(12,NTYE),
     +                M(LOTA(5,NCOL)),LOTA(5,NTYE),M(LOTA(6,NCOL)),
     +                LOTA(6,NTYE),M(LOTA(7,NCOL)),LOTA(7,NTYE),
     +                M(LOTA(8,NCOL)),LOTA(8,NTYE),NAR,IAXELO,NAXELO,
     +                AXELOC,LCPT(NTYE),NDSM,TAE6,NCOD1,NFPOBA,NDSDE,
     +                NTHELA,DUDT,ELEM(NN1+1),AXENOD,LXNOD,LSUP,
     +                TRAV,LTRAV,INDICE)
C
C        ===>  IMPRESSION DU SECOND MEMBRE
C             ----------------------------
         NMMAS = NMMAST/NBREMO
         NUTA  = NUTA + 1
         INDIC = 1
         IF ( NPEL1 .LE. NBRE )
     +   CALL ECRTAE(TAE6,TAE6,TAE6,NMMAS*NDSM,NTY,NPEL,NUTA,INDIC,LSUP)
         IF (NTY .EQ. 2) THEN
            CALL ASSMBR(M(IADELI),NDLEL,LVECT,LSUP,TAE6,
     +                  INDICE(3,KI+1),NDSM,M(IAB4),NTDL)
         ELSE IF (NTY .EQ. 5) THEN
            CALL ASSMBD(M(IADELI),NDLEL,LVECT,LSUP,TAE6,
     +                  INDICE(3,KI+1),NDSM,M(IAB4),NTDL)
         END IF
C
      END IF
   19 CONTINUE
      END
