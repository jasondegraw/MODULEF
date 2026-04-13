      SUBROUTINE THENE1(M,IOPT,NTACE,NCTE,NCEL,NDSM,LOTA,
     +                  MFR,NFTAE,NITAE,NTASD,NPROV,NL,DL1,DL2,NNTAE,
     +                  NFPOBA,IEMILI,IEFORC,NTHELA,AXENOD,LXNOD,
     +                  NZTAE,NZMAIL,NCOUL,IACOU,LCOU,LVECT,LTRAV,
     +                  LXBNL,ONMASS,ONRAID,ONSECM,ONCNTR,ENERGY,LOI)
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
C  NPROV     : 1 THERMIQUE ,  2  ELASTICITE
C  NL        : NOMBRE DE COMBINAISONS LINEAIRES MASSE RAIDEUR
C  DL1,DL2   : TABLEAUX CONTENANT LES COEFFICIENTS DE CES COMBINAISONS
C  NNTAE     : NOM DU TABLEAU A ASSOCIER PAR PROGRAMME A LA SD TAE
C              SI NL NON NUL (CE TABLEAU CONTIENT DL1,DL2)
C  NFPOBA    : NUMERO DU FICHIER EN ACCES DIRECT QUI CONTIENT LES
C              VALEURS DES FONCTIONS DE BASES ( ET DE LEURS DERIVEES )
C              SUR L ELEMENT DE REFERENCE
C  IEMILI    : 0 PAS DE S.D MILI , 1  LA S.D MILI EXISTE
C  IEFORC    : 0 PAS DE S.D FORC , 1  LA S.D FORC EXISTE
C ....................................................................
C   PROGRAMMEUR : MARINA VIDRASCU   *** INRIA ***   MODIFIE 1990
C ......................................................................
      CHARACTER*4 CHAR4,NUMALP*1
      DOUBLE PRECISION DL1,DL2,AXENOD
      COMMON/PAQUET/IPAQUE
      DIMENSION M(*),MFR(*),LOTA(12,*),NCEL(*),NCTE(4,*),IOPT(*),
     +          DL1(*),DL2(*),N(1),X(1),AXENOD(3,3,*),NZTAE(3,0:6),
     +          LL(13),NZMAIL(3,0:21)
      EXTERNAL ONMASS,ONRAID,ONSECM,ONCNTR,ENERGY,LOI
  100 FORMAT(' %% ERREUR THENE1 : INCOMPATIBILITE DANS LES ',
     +       'CARACTERISTIQUES DU TABLEAU ELEMENTAIRE NUMERO ',I6/)
  110 FORMAT(' TABLEAU LOTA : '/(' COLONNE :',I3/12(3X,I5)))
  115 FORMAT(' TABLEAU LOTA : '/(' COLONNE :',I3/12(3X,A4)))
  120 FORMAT(/
     +' TABLEAU ASSOCIE NUMERO     ------------  : ',I6/
     +' NOMBRE MAX DE MOTS NECESSAIRES AU STOCKAGE (NMMAST) :',I6/
     +' TYPE DU TABLEAU                             (NTYTA) :',I6/
     +' NOMBRE D''INDICES                           (NINDI) :',I6/
     +' CODE DE STOCKAGE                            (NSTOC) :',I6)
C
C            LES INITIALISATIONS
C            -------------------
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      IPA    = 1
      N1     = 1
      NDIM   = M(NZMAIL(2,2))
      MFR(1) = 1
      DO 1 I=2,4
    1    MFR(I) = 0
C
C            TABLEAU   TAE0
C            --------------
      NZTAE(3,0) = 32
      CALL  READRE(1,CHAR4(NZTAE(1,0)),NZTAE(2,0),NZTAE(3,0),M,N)
      IF (NTASD .LT. 0) THEN
          NTAS = -NTASD
          IEB  = 1
          NLIR = NTAS-1
      ELSE
          NTAS = NTASD
          NLIR = NTAS
          IEB  = 0
      END IF
      IF ( NL    .NE. 0)     NTAS = NTAS+1
      IF ( NCOUL .NE. 0)     NTAS = NTAS+1
      CALL INTAB0('TAE ',NITAE,NTAS,M(NZTAE(2,0)))
      IF ( NTAS .NE. 0 ) CALL COTASD(M,NLIR,NTAS,NZTAE(1,1),
     +                               NZTAE(2,1),NZTAE(3,1))
C
      IF ( NL .NE. 0 ) THEN
C
C        ASSOCIER LE TABLEAU QUI CONTIENT LES COEFFICIENTS
C        DES COMBINAISONS LINEAIRES MASSE-RAIDEUR
C
         IADES  = NZTAE(2,1) + 22*(NTAS-IEB-NCOUL-1) - 1
         L      = 4*NL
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
C        REMNEWR LE TABLEAU
C
         CALL TRTATA(DL1,M(IA),2*NL)
         CALL TRTATA(DL2,M(IA+2*NL),2*NL)
C
      END IF
      IF( IEB .NE. 0) THEN
         IATAE1 = NZTAE(2,1)
         IADES = IATAE1 +22*(NTAS-NCOUL-1) -1
         M(IADES+1) = ICHAR4('BDIR')
         M(IADES+3) = 0
         M(IADES+4) = 1
         CALL TRCHTA('TABLEAU VIDE',M(IADES+5),18)
      END IF
      IF ( NCOUL .NE. 0 ) THEN
C
C        ASSOCIER LE TABLEAU DES COULEURS
C
         IADES  = NZTAE(2,1) + 22*(NTAS-1) - 1
         CALL READRE(1,'TA'//NUMALP(NITAE)//'7',IA,LCOU,M,N)
C
         M(IADES+1) = ICHAR4('TA'//NUMALP(NITAE)//'7')
         M(IADES+2) = IA
         M(IADES+3) = LCOU
         M(IADES+4) = 1
         CALL TRCHTA(
     +        'TABLEAU DES COULEURS',
     +        M(IADES+5), 18)
C
C        REMNEWR LE TABLEAU
C
         CALL TRTATA(M(IACOU),M(IA),LCOU)
C
      END IF
C
C                TABLEAU TAE2
C                ------------
      NZTAE(3,2) = 16
      CALL READRE(1,CHAR4(NZTAE(1,2)),NZTAE(2,2),NZTAE(3,2),M,N)
      IATAE2 = NZTAE(2,2)
      NTYELM = M(NZMAIL(2,2)+2)
      NE     = M(NZMAIL(2,3))
      NOE    = M(NZMAIL(2,3)+1)
C
C  LE TABLEAU NDLN CONTIENT LE NBRE DE D.L ASSOCIE A CHAQUE NOEUD
C                  DE CHAQUE TYPE D'ELEMENT
C  ND = NOMBRE CONSTANT DE D.L EN TOUS LES NOEUDS , 0  SINON
C
      CALL CNDLN(M,IANDLN,LNOET,NNOMAX,ND,NDLMAX,NZMAIL)
C
      M(IATAE2)   = NE
      M(IATAE2+1) = NOE
      M(IATAE2+2) = NTACE
      M(IATAE2+3) = NNOMAX
      M(IATAE2+4) = ND
      M(IATAE2+5) = NDLMAX
      M(IATAE2+6) = NTYELM
      M(IATAE2+7) = LNOET
      M(IATAE2+9) = 0
      M(IATAE2+8) = NPROV
      IADES       = IATAE2 + 9
      DO 4 I=1,6
         M(IADES+I) = 0
    4 CONTINUE
      IF( IOPT(1) .NE. 0  .AND.  NL .EQ. 0 ) M(IADES+1) = 1
      IF( IOPT(2) .NE. 0  .AND.  NL .EQ. 0 ) M(IADES+2) = M(IADES+1)+1
      IF ( NL .NE. 0 ) THEN
         M(IADES+3) = 1
         M(IADES+4) = NL
         IF( IOPT(3) .NE. 0 ) M(IADES+5) = NL + 1
      ELSE
         IF( IOPT(3) .NE. 0 ) M(IADES+5) = MAX(M(IADES+1),M(IADES+2))+1
      END IF
      IF( IOPT(4) .NE. 0 ) M(IADES+6) = NTACE
C
C                   TABLEAU  TAE3
C                   -------------
      NZTAE(3,3) = NTYELM + LNOET
      CALL READRE(1,CHAR4(NZTAE(1,3)),NZTAE(2,3),NZTAE(3,3),M,N)
C
      DO 7 I=1,NTYELM
C        IAMAID = 13-EME TAB
         M(NZTAE(2,3)+I-1) = M(NZMAIL(2,13)+I-1)
    7 CONTINUE
      IA  = NZTAE(2,3) + NTYELM
      DO 8  I=1,LNOET
         M(IA+I-1) = M(IANDLN+I-1)
    8 CONTINUE
C
C
C                    TABLEAU TAE4
C                    ------------
      NZTAE(3,4) =  4*NTACE
      CALL READRE(1,CHAR4(NZTAE(1,4)),NZTAE(2,4),NZTAE(3,4),M,N)
      IATAE4     = NZTAE(2,4)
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
      LTRAV = 0
      DO 27 I=1,NTYELM
         JJ = 0
         NCODE  = NCTE(4,I)
         NCOD1  = NCEL(I)
         MFR(2) = MAX(MFR(2),NBFACE(NCOD1))
         MFR(3) = MAX(MFR(3),NBARET(NCOD1))
         MFR(4) = MAX(MFR(4),NBSOME(NCOD1))
C
         DO 1001 IC = 1,13
            LL(IC)   = 0
 1001    CONTINUE
C
C        === >     MATRICE DE MASSE
C                  ----------------    
         IF ( IOPT(1) .NE. 0 ) THEN
            JJ=1
C                
            CALL ONMASS(M,NDIM,NOCAL,IOPT(1),IOPT(3),NMMAST,NTYTA,
     +            NINDI,NSTOC,X,N1,N1,N,LL(1),N,LL(2),N,LL(3),N,
     +            LL(4),N,LL(9),N,LL(10),N,LL(11),N,LL(12),N,N,N,N,
     +            LCPT,N,NCODE,NFPOBA,N,N,AXENOD,LXNOD,LVECT,N,
     +            LL(13),N)
            IF (IPAQUE .EQ. 0) IPA = 0
C
            IF (I .EQ. 1) THEN
               M(IATAE4+4*(JJ-1))   = NMMAST
               M(IATAE4+4*(JJ-1)+1) = NTYTA
               M(IATAE4+4*(JJ-1)+2) = NINDI
               M(IATAE4+4*(JJ-1)+3) = NSTOC
            ELSE
               CALL TYPMOT(NTYTA,NBRR)
               CALL REAJUS(NBRR,M(IATAE4+4*(JJ-1)),NMMAST,
     +               M(IATAE4+4*(JJ-1)+3),NSTOC,
     +               M(IATAE4+4*(JJ-1)+2),NINDI,L1,L2,IPLONG)
               M(IATAE4+4*(JJ-1)) = MAX(M(IATAE4+4*(JJ-1)),NMMAST)
               IF( M(IATAE4+4*(JJ-1)+1) .NE. NTYTA ) THEN
                    WRITE (IMPRIM,100) JJ
                    STOP
               END IF
            END IF
            DO 1101 IC = 1,12
               LOTA(IC,I) = MAX(LOTA(IC,I),LL(IC))
               LL(IC)   = 0
 1101       CONTINUE
            LTRAV = MAX(LTRAV,LL(13))
         END IF
C
C                  MATRICE DE RAIDEUR
C                  ------------------
            IF( IOPT(2) .NE. 0 ) THEN
C            J = 2    OPTIM
            IF( NL .EQ. 0 ) JJ = JJ + 1
C
            CALL ONRAID(M,NDIM,NOCAL,IOPT(2),IOPT(3),NMMAST,NTYTA,
     +             NINDI,NSTOC,X,N1,N1,N,LL(5),N,LL(6),N,LL(7),N,
     +             LL(8),N,LL(9),N,LL(10),N,LL(11),N,LL(12), N,N,N,
     +             N,LCPT,N,NCODE,NFPOBA,N,N,AXENOD,LXNOD,LVECT,N,
     +             LL(13),N)
            IF (IPAQUE .EQ. 0) IPA = 0
C
            IF (I .EQ. 1 .AND. NL .EQ. 0) THEN
               M(IATAE4+4*(JJ-1))   = NMMAST
               M(IATAE4+4*(JJ-1)+1) = NTYTA
               M(IATAE4+4*(JJ-1)+2) = NINDI
               M(IATAE4+4*(JJ-1)+3) = NSTOC
            ELSE
               CALL TYPMOT(NTYTA,NBRR)
               CALL REAJUS(NBRR,M(IATAE4+4*(JJ-1)),NMMAST,
     +                  M(IATAE4+4*(JJ-1)+3),NSTOC,
     +                  M(IATAE4+4*(JJ-1)+2),NINDI,L1,L2,IPLONG)
               M(IATAE4+4*(JJ-1)) = MAX(M(IATAE4+4*(JJ-1)),NMMAST)
               IF( M(IATAE4+4*(JJ-1)+1) .NE. NTYTA ) THEN
                    WRITE (IMPRIM,100) JJ
                    STOP
               END IF
            END IF
            DO 1102 IC = 1,12
               LOTA(IC,I) = MAX(LOTA(IC,I),LL(IC))
               LL(IC)   = 0
 1102       CONTINUE
            LTRAV = MAX(LTRAV,LL(13))
C
         END IF
C
C                  SECOND MEMBRE ELEMENTAIRE
C                   -------------------------
         IF( IOPT(3) .NE. 0 ) THEN
C
C            J = 3    OPTIM
            IF (NL .EQ. 0) THEN
                JJ = JJ + 1
            ELSE
                JJ = NL + 1
            END IF
C
            CALL ONSECM(M,NDIM,NOCAL,IOPT(3),IOPT(2),NMMAST,NTYTA,
     +            NINDI,NSTOC,X,N1,N1,N,LL(9),N,LL(10),N,LL(11),
     +            N,LL(11),N,LL(5),N,LL(6),N,LL(7),N,LL(8),N,N,N,N,
     +            LCPT,NDSM,N,NCODE,NFPOBA,N,NTHELA,N,N,AXENOD,
     +            LXNOD,LVECT,N,LL(13),N)
            IF (IPAQUE .EQ. 0) IPA = 0
C
            IF (I .EQ. 1) THEN
               M(IATAE4+4*(JJ-1))   = NMMAST
               M(IATAE4+4*(JJ-1)+1) = NTYTA
               M(IATAE4+4*(JJ-1)+2) = NINDI
               M(IATAE4+4*(JJ-1)+3) = NSTOC
            ELSE
               M(IATAE4+4*(JJ-1)) = MAX(M(IATAE4+4*(JJ-1)),NMMAST)
               IF( M(IATAE4+4*(JJ-1)+1) .NE. NTYTA ) THEN
                    WRITE (IMPRIM,100) JJ
                    STOP
               END IF
            END IF
            DO 1103 IC = 1,12
               LOTA(IC,I) = MAX(LOTA(IC,I),LL(IC))
               LL(IC)   = 0
 1103       CONTINUE
            LTRAV = MAX(LTRAV,LL(13))
      END IF
C
C                  LE FLUX OU LES CONTRAINTES
C                  --------------------------
         IF( IOPT(4) .NE. 0 ) THEN
C            J     = 4      OPTIM
            JJ    = JJ + 1
C
            CALL ONCNTR(M,NDIM,NOCAL,IOPT(4),IOPT(3),NMMAST,NTYTA,
     +             NINDI,NSTOC,X,N1,N1,N,LL(5),N,LL(6),N,LL(7),N,
     +             LL(8),N,LL(9),N,LL(10),N,LL(11),N,LL(11),N,N,N,
     +             N,LCPT,NDSM,N,NCODE,NFPOBA,N,NTHELA,N,N,AXENOD,
     +             LXNOD,LVECT,N,LL(13),N)
            IF (IPAQUE .EQ. 0) IPA = 0
C
            IF (I .EQ. 1) THEN
               M(IATAE4+4*(JJ-1))   = NMMAST
               M(IATAE4+4*(JJ-1)+1) = NTYTA
               M(IATAE4+4*(JJ-1)+2) = NINDI
               M(IATAE4+4*(JJ-1)+3) = NSTOC
            ELSE
               M(IATAE4+4*(JJ-1)) = MAX(M(IATAE4+4*(JJ-1)),NMMAST)
               IF( M(IATAE4+4*(JJ-1)+1) .NE. NTYTA ) THEN
                    WRITE (IMPRIM,100) JJ
                    STOP
               END IF
            END IF
            DO 1104 IC = 1,12
               LOTA(IC,I) = MAX(LOTA(IC,I),LL(IC))
 1104       CONTINUE
            LTRAV = MAX(LTRAV,LL(13))
         END IF
   27 CONTINUE 
C
      NN = NTYELM + 2
      IPAQUE = IPA
      IF (IPAQUE .NE. 0 ) THEN
         M(IATAE2+9) = -LVECT
         M(IATAE2+3) = M(IATAE2+3)*LVECT
         NNOMAX      = NNOMAX*LVECT
      END IF
C
C     MISE A JOUR DES CARACTERISTIQUES DU SECOND TABLEAU QUAND LE
C     PREMIER EXISTE AUSSI
C
C
C    REMNEWR LES CARACTERISTIQUES DES AUTRES TABLEAUX
C
      DO 28 K=2,NL
         DO 28  I=1,4
            M(IATAE4+4*(K-1)-1+I) = M(IATAE4+I-1)
   28 CONTINUE
C
C                       TABLEAU  TAE5
C                       -------------
      NZTAE(3,5) = NNOMAX + 2
      CALL READRE(1, CHAR4(NZTAE(1,5)),NZTAE(2,5),NZTAE(3,5),M,N)
C
C                       TABLEAU TAE6
C                       ------------
      L6    = 0
      NTYTA = 0
      DO 32 J=1,NTACE
         L6    = MAX(L6,M(IATAE4+4*(J-1)))
         NTYTA = MAX(NTYTA,M(IATAE4+4*(J-1)+1))
   32 CONTINUE
      NZTAE(3,6) = L6+2
      CALL READRE(NTYTA,CHAR4(NZTAE(1,6)),NZTAE(2,6),NZTAE(3,6),M,N)
C
C
C     CREER LES TABLEAUX VOL,SUR,LIGNE,POINT
C     --------------------------------------
C     POUR LA MATRICE DE RAIDEUR (FLUX,CONTRAINTES)
C
      NTYTA = M(IATAE4+1)
      CALL TYPMOT(NTYTA,NBREM1)
      IF (IEB .NE. 0) THEN
         DO 41 I = 1,NTYELM
           IF (LOTA(12,I) .EQ. 0) THEN
            IF (NPROV .EQ. 1) THEN
               LOTA(12,I) = NBREM1*NDSM
            ELSE
               LOTA(12,I) = NDLMAX*NBREM1*NDSM
            END IF
           ENDIF
   41    CONTINUE
      END IF
C LES NOMS:
C
      LOTA(1,NTYELM+2) = ICHAR4(':MVO')
      LOTA(2,NTYELM+2) = ICHAR4(':MSU')
      LOTA(3,NTYELM+2) = ICHAR4(':MAR')
      LOTA(4,NTYELM+2) = ICHAR4(':MPO')
C
      CALL TRTATA(LOTA(1,NTYELM+2),LOTA(5,NTYELM+2),4)
C
      LOTA(9 ,NTYELM+2) = ICHAR4(':SVO')
      LOTA(10,NTYELM+2) = ICHAR4(':SSU')
      LOTA(11,NTYELM+2) = ICHAR4(':SAR')
      LOTA(12,NTYELM+2) = ICHAR4(':SPO')
C
      DO 6 I=1,4
         LL1 = 0
         LL2 = 0
         LL3 = 0
         DO 5 J=1,NTYELM
            LL1  = MAX0(LL1,ABS(LOTA(I,J)))
            LL2  = MAX0(LL2,ABS(LOTA(I+4,J)))
            LL3  = MAX0(LL3,ABS(LOTA(I+8,J)))
    5    CONTINUE
         L = (LL1+LL2)*MAX(MFR(I),1)*LVECT
         IF(L .NE. 0) THEN
            CALL READRE(NTYTA,CHAR4(LOTA(I,NTYELM+2)),LOTA(I,NTYELM+1),
     +                  L,M,N)
            LOTA(I+4,NTYELM+1) = LOTA(I,NTYELM+1)+
     &                            LL1*MAX(MFR(I),1)*LVECT
         END IF
         IF(LL3 .NE. 0)
     +      CALL READRE(NTYTA,CHAR4(LOTA(I+8,NTYELM+2)),
     +      LOTA(I+8,NTYELM+1),LL3*MAX(MFR(I),1)*LVECT,M,N)
    6 CONTINUE
      IF( IMPRE .LT. -3 ) WRITE (IMPRIM,110) (I,(LOTA(J,I),J=1,12),I=1,
     +  ( NTYELM+1))
       IF( IMPRE .LT. -3 ) WRITE (IMPRIM,115) NN,(LOTA(J,NN),J=1,12)
       END
