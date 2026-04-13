      SUBROUTINE THERM1(M,IOPT,NTACE,NCTE,NCEL,NDSM,LOTA,
     +                  MFR,NFTAE,NITAE,NTASD,NPROV,NL,DL1,DL2,NNTAE,
     +                  NMETAE,NFPOBA,IEMILI,IEFORC,NTHELA,AXENOD,LXNOD)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : MODULE  QUI CREE LES PREMIERS TABLEAUX DE LA S.D. TAE
C  ---   LES  S.D.E  MAIL ET COOR ONT ETE ADRESSEES DANS  LE PROGRAMME
C        APPELANT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  --------------
C  M       : SUPER TABLEAU DE TRAVAIL
C  IOPT    : OPTION DE CALCUL
C            IOPT(1) = 0 PAS DE MATRICE DE MASSE  , 1 SINON
C            IOPT(2) = 0 PAS DE MATRICE DE RAIDEUR , 1 SINON
C            IOPT(3) = 0 PAS DE SECOND MEMBRE , 1 SINON
C            IOPT(4) = 0 PAS DE CONTRAINTES (FLUX) , 1 SINON
C  NTACE   : NOMBRE DE TABLEAUX ELEMENTAIRES ASSOCIES
C  NCTE,NCEL : TABLEAUX DECRIVANT LES ELEMENTS
C  NDSM    : NOMBRE DE CAS DE CHARGE ( SECONDS MEMBRES )
C  LOTA    : TABLEAU QUI REGROUPE LES NOMS , ADRESSES , LONGUEURS DES
C            TABLEAUX DE TRAVAIL QUI CONTIENNENT LES CONSTANTES DU
C            MATERIAU . DANS CE SP LES LONGUEURS DE CES TABLEAUX SONT
C            MISES A JOUR
C  MFR     : TABLEAU DU NOMBRE DE FACES,ARETES,POINTS
C  NF(NI)TAE : NUMERO DE SUPPORT ET DE NIVEAU DE LA S.D TAE
C  NTASD     : NOMBRE DE TABLEAUX ASSOCIES A LA SD
C  NPROV     : 1 THERMIQUE ,  2  ELASTICITE , 5MAXWELL
C  NL        : NOMBRE DE COMBINAISONS LINEAIRES MASSE RAIDEUR
C  DL1,DL2   : TABLEAUX CONTENANT LES COEFFICIENTS DE CES COMBINAISONS
C  NNTAE     : NOM DU TABLEAU A ASSOCIER PAR PROGRAMME A LA SD TAE
C              SI NL NON NUL (CE TABLEAU CONTIENT DL1,DL2)
C  NFPOBA    : NUMERO DU FICHIER EN ACCES DIRECT QUI CONTIENT LES
C              VALEURS DES FONCTIONS DE BASES ( ET DE LEURS DERIVEES )
C              SUR L ELEMENT DE REFERENCE
C  NMETAE    : NOMBRE DE MOTS TRANSFERES SUR FICHIER NFTAE
C  IEMILI    : 0 PAS DE S.D MILI , 1  LA S.D MILI EXISTE
C  IEFORC    : 0 PAS DE S.D FORC , 1  LA S.D FORC EXISTE
C ....................................................................
C   PROGRAMMEUR : MARINA VIDRASCU   *** INRIA ***
C ......................................................................
      CHARACTER*4 CHAR4
      DOUBLE PRECISION DL1,DL2,AXENOD
      DIMENSION M(*),MFR(*),LOTA(12,*),NCEL(*),NCTE(4,*),IOPT(*),
     +          DL1(*),DL2(*),N(1),X(1),AXENOD(3,3,*),NZMAIL(67)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/TITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,NTAE5,IATAE5,LTAE5,
     +                   NTAE6,IATAE6,LTAE6
      COMMON/ALMAIL/NEMAIL,
     +  NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +  NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +  NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +  NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +  NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +  NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +  NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +  NMAIL,IAMAIL,LMAIL
      COMMON/ALCOOR/NECOOR,NCOO0,IACOO0,LCOO0,NCOO1,IACOO1,LCOO1,
     +                     NCOO2,IACOO2,LCOO2,NCOO3,IACOO3,LCOO3,
     +                     NCOO4,IACOO4,LCOO4
      EQUIVALENCE(NEMAIL,NZMAIL(1))
C
C            LES INITIALISATIONS
C            -------------------
      N1     = 1
      NDIM   = M(IAMAI2)
      MFR(1) = 1
      DO 1 I=2,4
    1    MFR(I)=0
C
C            TABLEAU   TAE0
C            --------------
      L1     = 32
      LTAE0 = MAX(LTAE0,L1)
      CALL  READRE(1,CHAR4(NTAE0),IATAE0,LTAE0,M,N)
      IF (NTASD .LT. 0) THEN
          NTAS = -NTASD
          IEB  = 1
          NLIR = NTAS-1
      ELSE
          NTAS = NTASD
          NLIR = NTAS
          IEB  = 0
      END IF
      IF ( NL .NE. 0)  NTAS = NTAS+1
      CALL INTAB0('TAE ',NITAE,NTAS,M(IATAE0))
      IF ( NTAS .NE. 0 ) CALL COTASD(M,NLIR,NTAS,NTAE1,IATAE1,LTAE1)
C
      IF ( NL .NE. 0 ) THEN
C
C        ASSOCIER LE TABLEAU QUI CONTIENT LES COEFFICIENTS
C        DES COMBINAISONS LINEAIRES MASSE-RAIDEUR
C
         IADES  = IATAE1 + 22*(NTAS-IEB-1) - 1
         L      = 4*NL
         IA     = 0
         CALL READRE(5,CHAR4(NNTAE),IA,L,M,N)
C
         M(IADES+1) = NNTAE
         M(IADES+2) = IA
         M(IADES+3) = L
         M(IADES+4) = 5
         CALL TRCHTA(
     +        'COEFFICIENTS DES COMBINAISONS LINEAIRES MASSE-RAIDEUR',
     +        M(IADES+5), 18)
C
C        REMPLIR LE TABLEAU
C
         CALL TRTATA(DL1,M(IA),2*NL)
         CALL TRTATA(DL2,M(IA+2*NL),2*NL)
C
      END IF
      IF( IEB .NE. 0) THEN
         IADES = IATAE1 +22*(NTAS-1) -1
         M(IADES+1) = ICHAR4('BDIR')
         M(IADES+3) = 0
         M(IADES+4) = 1
         CALL TRCHTA('TABLEAU VIDE',M(IADES+5),18)
      END IF
C
C                TABLEAU TAE2
C                ------------
      L2     = 16
      LTAE2  = MAX(LTAE2,L2)
      CALL READRE(1,CHAR4(NTAE2),IATAE2,LTAE2,M,N)
      NTYELM = M(IAMAI2+2)
      NE     = M(IAMAI3)
      NOE    = M(IAMAI3+1)
C
C  LE TABLEAU NDLN CONTIENT LE NBRE DE D.L ASSOCIE A CHAQUE NOEUD
C                  DE CHAQUE TYPE D'ELEMENT
C  ND = NOMBRE CONSTANT DE D.L EN TOUS LES NOEUDS , 0  SINON
C
      IANDLN = 0
      CALL CNDLN(M,IANDLN,LNOET,NNOMAX,ND,NDLMAX,NZMAIL(2))
C
      M(IATAE2)   = NE
      M(IATAE2+1) = NOE
      M(IATAE2+2) = NTACE
      M(IATAE2+3) = NNOMAX
      M(IATAE2+4) = ND
      M(IATAE2+5) = NDLMAX
      M(IATAE2+6) = NTYELM
      M(IATAE2+7) = LNOET
      M(IATAE2+9) = IOPT(4) + 10*IOPT(3) + 100*IOPT(2) + 1000*IOPT(1)
      M(IATAE2+8) = NPROV
      IADES       = IATAE2 + 9
      DO 4 I=1,6
         M(IADES+I) = 0
    4 CONTINUE
      IF( IOPT(1) .NE. 0  .AND.  NL .EQ. 0 ) M(IADES+1) = 1
      IF( IOPT(2) .NE. 0  .AND.  NL .EQ. 0 ) M(IADES+2) = M(IADES+1) + 1
      IF( NL .EQ. 0 ) GO TO 5
      M(IADES+3) = 1
      M(IADES+4) = NL
      IF( IOPT(3) .NE. 0 ) M(IADES+5) = NL + 1
      GO TO 6
C
    5 CONTINUE
      IF( IOPT(3) .NE. 0 ) M(IADES+5) = MAX(M(IADES+1),M(IADES+2)) + 1
    6 CONTINUE
      IF( IOPT(4) .NE. 0 ) M(IADES+6) = NTACE
C
C                   TABLEAU  TAE3
C                   -------------
      L3      = NTYELM + LNOET
      LTAE3   = MAX(LTAE3,L3)
      CALL READRE(1,CHAR4(NTAE3),IATAE3,LTAE3,M,N)
C
      DO 7 I=1,NTYELM
         M(IATAE3+I-1) = M(IAMAID+I-1)
    7 CONTINUE
      IA  = IATAE3 + NTYELM
      DO 8  I=1,LNOET
         M(IA+I-1) = M(IANDLN+I-1)
    8 CONTINUE
C
C
C                    TABLEAU TAE4
C                    ------------
      L4     = 4*NTACE
      LTAE4  = MAX(LTAE4,L4)
      CALL READRE(1,CHAR4(NTAE4),IATAE4,LTAE4,M,N)
C
C  LES CARACTERISTIQUES DES TABLEAUX ASSOCIES SONT OBTENUES  PAR UN
C  PREMIER APPEL DES ELEMENTS DE LA BIBLIOTHEQUE
C
C  LES TABLEAUX ELEMENTAIRES SONT STOCKES DANS L'ORDRE SUIVANT:
C                            MATRICE DE MASSE
C                            MATRICE DE RAIDEUR
C                            SECOND MEMBRE ELEMENTAIRE
C                            CONTRAINTES OU FLUX
C     BOUCLE SUR LES TYPES D'ELEMENT
C     -------------------------------
      NOCAL = 1
      DO 27 I=1,NTYELM
         JJ = 0
         NCODE  = NCTE(4,I)
         NCOD1  = NCEL(I)
         MFR(2) = MAX(MFR(2),NBFACE(NCOD1))
         MFR(3) = MAX(MFR(3),NBARET(NCOD1))
         MFR(4) = MAX(MFR(4),NBSOME(NCOD1))
C
C
C                  MATRICE DE MASSE
C                  ----------------
         IF( IOPT(1) .EQ. 0 ) GO TO  11
C
C    POUR LA MATRICE DE MASSE
C
         LVOLM = 0
         LSURM = 0
         LAREM = 0
         LPOIM = 0
C
C    POUR LES SECONDS MEMBRES
C
         LVOLS = 0
         LSURS = 0
         LARES = 0
         LPOIS = 0
         J     = 1
         JJ    = 1
C
         GO TO (91,92,999,999,95),NPROV
C
   91    CALL THMASS(M,NDIM,NOCAL,IOPT(1),IOPT(3),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLM,N,LSURM,N,LAREM,N,LPOIM,
     +               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,N,N,N,LCPT,N,NCODE,NFPOBA,N)
         GO TO 20
C
   92    CALL ELMASS(M,NDIM,NOCAL,IOPT(1),IOPT(3),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLM,N,LSURM,N,LAREM,N,LPOIM,
     +               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,N,N,N,LCPT,N,NCODE,NFPOBA,N,N,AXENOD,LXNOD)
         GO TO 20
   95   CALL MAMASS(M,NDIM,NOCAL,IOPT(1),IOPT(3),NMMAST,NTYTA,NINDI,
     *               NSTOC,X,N1,N1,N,LVOLM,N,LSURM,N,LAREM,N,LPOIM,
     *               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     *               N,N,N,N,LCPT,N,NCODE,NFPOBA,N)
        GO TO 20
   11    CONTINUE
C
C                  MATRICE DE RAIDEUR
C                  ------------------
         IF( IOPT(2) .EQ. 0 ) GO TO 14
C
C    POUR LA MATRICE DE RAIDEUR
C
         LVOLR = 0
         LSURR = 0
         LARER = 0
         LPOIR = 0
C
C    POUR LES SECONDS MEMBRES
C
         LVOLS = 0
         LSURS = 0
         LARES = 0
         LPOIS = 0
         J     = 2
         JJ    = JJ + 1
         IF( NL .NE. 0 ) JJ = JJ - 1
C
         GO TO (121,122,999,999,125),NPROV
  121    CALL THRAID(M,NDIM,NOCAL,IOPT(2),IOPT(3),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLR,N,LSURR,N,LARER,N,LPOIR,
     +               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,N,N,ZN,LCPT,N,NCODE,NFPOBA,N)
         GO TO 20
C
  122    CALL ELRAID(M,NDIM,NOCAL,IOPT(2),IOPT(3),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLR,N,LSURR,N,LARER,N,LPOIR,
     +               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,N,N,N,LCPT,N,NCODE,NFPOBA,N,N,AXENOD,LXNOD)
         GO TO 20
C
  125    CALL MARAID(M,NDIM,NOCAL,IOPT(2),IOPT(3),NMMAST,NTYTA,NINDI,
     *               NSTOC,X,N1,N1,N,LVOLR,N,LSURR,N,LARER,N,LPOIR,
     *               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     *               N,N,N,N,LCPT,N,NCODE,NFPOBA,N)
        GO TO 20
C
   14    CONTINUE
C
C                  SECOND MEMBRE ELEMENTAIRE
C                  -------------------------
         NTAC = JJ
         IF( NL .NE. 0 ) NTAC = NL
         JJ   = NTAC
         IF( IOPT(3) .EQ. 0 ) GO TO 17
C
C    POUR LA MATRICE DE RAIDEUR
C
         LVOLR = 0
         LSURR = 0
         LARER = 0
         LPOIR = 0
C
C    POUR LES SECONDS MEMBRES
C
         LVOLS = 0
         LSURS = 0
         LARES = 0
         LPOIS = 0
C
         J = 3
         JJ = NTAC+1
C
         GO TO (151,152,999,999,155),NPROV
C
  151    CALL THSECM(M,NDIM,NOCAL,IOPT(3),IOPT(2),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,LVOLR,N,LSURR,N,LARER,N,LPOIR,
     +               N,N,N,ZN,LCPT,NDSM,N,NCODE,NFPOBA,N,NTHELA,N)
         GO TO 20
C
  152    CALL ELSECM(M,NDIM,NOCAL,IOPT(3),IOPT(2),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,LVOLR,N,LSURR,N,LARER,N,LPOIR,N,N,N,N,
     +               LCPT,NDSM,N,NCODE,NFPOBA,N,NTHELA,N,N,AXENOD,LXNOD)
         GO TO 20
C
  155    CALL MASECM(M,NDIM,NOCAL,IOPT(3),IOPT(2),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,LVOLR,N,LSURR,N,LARER,N,LPOIR,
     +               N,N,N,N,LCPT,NDSM,N,NCODE,NFPOBA,N)
        GO TO 20
   17    CONTINUE
C
C                  LE FLUX OU LES CONTRAINTES
C                  --------------------------
         IF( IOPT(4) .EQ. 0 ) GO TO 27
C
C    POUR LA MATRICE DE RAIDEUR
C
         LVOLR = 0
         LSURR = 0
         LARER = 0
         LPOIR = 0
C
C    POUR LES SECONDS MEMBRES
C
         LVOLS = 0
         LSURS = 0
         LARES = 0
         LPOIS = 0
         J     = 4
         JJ    = JJ + 1
         GO TO (181,182,999,999,999),NPROV
  181    CONTINUE
         CALL THCNTR(M,NDIM,NOCAL,IOPT(4),IOPT(3),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLR,N,LSURR,N,LARER,N,LPOIR,
     +               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,
     +               N,N,N,N,LCPT,NDSM,N,NCODE,NFPOBA,N,NTHELA,N)
         GO TO 20
  182    CONTINUE
         CALL ELCNTR(M,NDIM,NOCAL,IOPT(4),IOPT(3),NMMAST,NTYTA,NINDI,
     +               NSTOC,X,N1,N1,N,LVOLR,N,LSURR,N,LARER,N,LPOIR,
     +               N,LVOLS,N,LSURS,N,LARES,N,LPOIS,N,N,N,N,
     +               LCPT,NDSM,N,NCODE,NFPOBA,N,NTHELA,N,N,AXENOD,LXNOD)
   20    CONTINUE
         IF( I .GE. 2) GO TO  (21,21,22,22),J
         IF( J .EQ. 2  .AND.  NL .NE .0 ) GO TO 21
C
         M(IATAE4+4*(JJ-1))   = NMMAST
         M(IATAE4+4*(JJ-1)+1) = NTYTA
         M(IATAE4+4*(JJ-1)+2) = NINDI
         M(IATAE4+4*(JJ-1)+3) = NSTOC
         GO TO (24,25,25,25),J
C
   21    CONTINUE
         CALL TYPMOT(NTYTA,NBRR)
         CALL REAJUS(NBRR,M(IATAE4+4*(JJ-1)),NMMAST,
     +               M(IATAE4+4*(JJ-1)+3),NSTOC,
     +               M(IATAE4+4*(JJ-1)+2),NINDI,L1,L2,IPLONG)
   22    M(IATAE4+4*(JJ-1)) = MAX(M(IATAE4+4*(JJ-1)),NMMAST)
         IF( M(IATAE4+4*(JJ-1)+1) .NE. NTYTA ) GO TO 23
         GO TO (24,25,25,25),J
   23    WRITE (IMPRIM,100) JJ
         STOP
   24    LOTA(1,I) = LVOLM
         LOTA(2,I) = LSURM
         LOTA(3,I) = LAREM
         LOTA(4,I) = LPOIM
         GO TO 26
C
   25    LOTA(5,I) = MAX(LOTA(5,I),LVOLR)
         LOTA(6,I) = MAX(LOTA(6,I),LSURR)
         LOTA(7,I) = MAX(LOTA(7,I),LARER)
         LOTA(8,I) = MAX(LOTA(8,I),LPOIR)
C
   26    LOTA(9,I) = MAX(LOTA(9,I),LVOLS)
         LOTA(10,I)= MAX(LOTA(10,I),LSURS)
         LOTA(11,I)= MAX(LOTA(11,I),LARES)
         LOTA(12,I)= MAX(LOTA(12,I),LPOIS)
         GO TO(11,14,17,27),J
C
   27 CONTINUE
      NN = NTYELM + 2
      IF( IMPRE .LT. -3 ) WRITE (IMPRIM,110) (I,(LOTA(J,I),J=1,12),I=1,
     +   NN)
C
C     MISE A JOUR DES CARACTERISTIQUES DU SECOND TABLEAU QUAND LE
C     PREMIER EXISTE AUSSI
C
      IF( IOPT(1) .EQ. 0  .AND.  IOPT(2) .EQ. 0 ) GO TO 29
      IF(NL .LE. 1 ) GO TO 29
C
C    REMPLIR LES CARACTERISTIQUES DES AUTRES TABLEAUX
C
      DO 28 K=2,NL
         DO 28  I=1,4
            M(IATAE4+4*(K-1)-1+I) = M(IATAE4+I-1)
   28 CONTINUE
C
   29 CONTINUE
C
C                       TABLEAU  TAE5
C                       -------------
C     IL FAUT SEULEMENT ADRESSER CE TABLEAU
C
      L     = NNOMAX + 2
      LTAE5 = MAX(LTAE5,L)
      CALL READRE(1, CHAR4(NTAE5),IATAE5,LTAE5,M,N)
C
C                       TABLEAU TAE6
C                       ------------
      L6    = 0
      NTYTA = 0
      DO 32 J=1,NTACE
         L6    = MAX(L6,M(IATAE4+4*(J-1)))
         NTYTA = MAX(NTYTA,M(IATAE4+4*(J-1)+1))
   32 CONTINUE
      LTAE6 = MAX(LTAE6,L6+2)
      CALL READRE(NTYTA,CHAR4(NTAE6),IATAE6,LTAE6,M,N)
C
      NMETAE = 0
      RETURN
999   WRITE (IMPRIM,109) NPROV
C
C 100 FORMAT(' %% ERROR THERM1 : INCOMPATIBILITY IN THE ',              #GB
C    +       'CHARACTERISTICS OF THE ELEMENT ARRAY NUMBER ',I6/)        #GB
C 109 FORMAT('ERROR : NPROV = ',I6,'THIS CASE IS NOT PROGRAMMED         #GB
C    +  IN THERM2'/,'NPROV=1 THERMAL,2 ELASTICIYE,5 MAXWELL'/           #GB
C    + ' FOR NPROV=5 THERE IS NO FLUX CALCULATION')                     #GB
C 110 FORMAT(' TABLE LOTA : '/(' COLUMN :',I3/12(3X,I5)))               #GB
C 120 FORMAT(/                                                          #GB
C    +' ASSOCIATED ARRAY NUMBER               ------------  : ',I6/     #GB
C    +' MAX NUMBER OF WORDS NECESSARY FOR STORAGE  (NMMAST) :',I6/      #GB
C    +' TYPE OF ARRAY                               (NTYTA) :',I6/      #GB
C    +' NUMBER OF INDICES                           (NINDI) :',I6/      #GB
C    +' STORAGE CODE                                (NSTOC) :',I6)      #GB
C
  100 FORMAT(' %% ERREUR THERM1 : INCOMPATIBILITE DANS LES ',           #F
     +       'CARACTERISTIQUES DU TABLEAU ELEMENTAIRE NUMERO ',I6/)     #F
  109 FORMAT('ERREUR : NPROV = ',I6,'CE CAS N EST PAS PROGRAMME         #F
     +  DANS THERM2'/,'NPROV=1 THERMIQUE,2 ELASTICITE,5 MAXWELL'/       #F
     + ' POUR NPROV=5 IL N Y PAS PAS DE CALCUL DE FLUX')                #F
  110 FORMAT(' TABLEAU LOTA : '/(' COLONNE :',I3/12(3X,I5)))            #F
  120 FORMAT(/                                                          #F
     +' TABLEAU ASSOCIE NUMERO     ------------  : ',I6/                #F
     +' NOMBRE MAX DE MOTS NECESSAIRES AU STOCKAGE (NMMAST) :',I6/      #F
     +' TYPE DU TABLEAU                             (NTYTA) :',I6/      #F
     +' NOMBRE D''INDICES                            (NINDI) :',I6/     #F
     +' CODE DE STOCKAGE                            (NSTOC) :',I6)      #F
C
      END
