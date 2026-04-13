      SUBROUTINE SSPHMR(M,IPROFI,NFA1P,NFHYMB,ADRA,A,B,C,C1,ADRB,
     +VV4,NODLB,LNOBL,NROOT,NC,NCI,N,NOSTRA,MANAG,INITXO,IFACTO,
     +TETATO,R,D,VEC,AR,BR,W,V,MUTA,ERVL,EIGV,VP,NSMA,NHYP,LPAGE,
     +NCODST,DIAG,DIAGB,LDIAG,NFA2P,NBPAGE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES VALEURS ET VECTEURS PROPRES EIGV ET VP DU PB:
C  ---   (A-EIGV*B) * VP = 0
C       A ET B MATRICES SOUS FORME 'HYMA' A NON DIAGONALE
C       PAR LA METHODE DE L ITERATION SIMULTANEE INVERSE
C           LA B-ORTHONORMALISATION
C           L ANALYSE DE RAYLEIGH-RITZ SUR L ESPACE ITERE
C       VERSION SIMPLE PRECISION ( APPELE PAR SSPAHM )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C -------------------
C M      : SUPER-TABLEAU
C IPROFI : 0 B DIAGONALE, 1 A ET B DE MEME PROFIL, 2 SI A CONTIENT B
C NFA1P : NO DE FICHIER EN ACCES DIRECT (>0 ICI) CONTENANT A NON FACTOR
C NFHYMB : NO DE FICHIER EN ACCES (>0 ICI) CONTENANT B
C ADRA   : MATRICE DES ADRESSES DE A
C A,B    : PAGES DE A OU B DE DIMENSION NSMA*NSMA
C C,C1   : PAGES DE DIMENSION = MAX(LPAGE,NC*NSMA)
C ADRB   : MATRICE DES ADRESSES DE B
C VV4    : VECTEUR (NCI,N) DES VECTEURS PROPRES DEJA CALCULES EN CAS DE
C        VALEURS PROPRES OUBLIEES . VP SINON .
C NODLB  : LISTE DES NOS DES D.L.  BLOQUES A 0 , EN NOMBRE LNOBL
C NROOT  : NBRE DE VALEURS ET VECTEURS PROPRES A CALCULER
C NC     : MAJORATION DE NROOT
C NCI    : NBRE DE VALEURS ET VECTEURS PROPRES DEJA CALCULES
C N      : NBRE TOTAL DE D.L.
C NOSTRA : NBRE D ITERATIONS DEMANDEES.  0=> STRATEGIE AUTOMATIQUE
C MANAG   : TABLEAU DESCRIPTIF DE CHAQUE ITERATION DEMANDEE
C           CONTENU VOIR BROCHURE
C INITXO : 0  XO ESPACE DE DEPART DEJA DANS VP
C          1  XO METHODE BATHE
C          2,3,4  XO GENERE ALEATOIREMENT
C          5  DIAGNOSTIC ET ARRET
C IFACTO : 0 SI A N EST PAS FACTORISEE. 1 SINON
C TETATO : FACTEUR DE TRANSLATION (A=>A-TETATO*B)
C R,D,VEC,AR,BR,W,V,MUTA,ERVL:TABLEAUX AUXILIAIRES
C LPAGE  : LONGUEUR D UNE PAGE
C NCODST : CODE DE STOCKAGE DE B
C DIAG   : TABLEAU CONTENANT TOUT OU PARTIE DES ELTS DIAGONAUX DE LA
C          DECOMPOSITION DE A ,DE LONGUEUR LDIAG
C DIAGB  : TABLEAU AUXILIAIRE
C NFA2P  : FICHIER EN ACCES DIRECT (>0 ICI) CONTENANT LA FACTORISEE DE A
C NBPAGE : NBRE DE PAGES DE A ET B SI IPROFI=1
C PARAMETRES-RESULTATS :
C --------------------
C EIGV   : TABLEAU DES NC VALEURS PROPRES CALCULEES
C VP     : TABLEAU DES NC VECTEURS PROPRES CALCULES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C  ...................................................................
      INTEGER ADRA,ADRB
      DOUBLE PRECISION D1,D2
      DIMENSION V(N),VP(NC,N),D(NC),EIGV(NC),A(NSMA,*),MANAG(*),R(NC,N),
     +VEC(NC,NC),AR(NC,NC),BR(NC,NC),W(N),ERVL(*),MUTA(NC),NODLB(*),
     +VV4(*),B(NSMA,*),C(NSMA,*),C1(NSMA,*),ADRA(*),ADRB(*),
     +DIAG(*),DIAGB(*),M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IMPLEC,INILEC,FILLER
  100 FORMAT(' APPROXIMATION DE X0        (INITX0) : ',I6)
   19 FORMAT(' %% ERREUR SSPHMR : 4 METHODES D''INITIALISATION X0',
     +       ' EPUISEES ')
   31 FORMAT(' NOMBRE D''ITERATIONS MAXIMUM (NITEM) : ',I6//
     +     5('  MANAG(',I2,') : ',I1)/)
   33 FORMAT(' ITERATION ',I3,' SIMULTANEE SIMPLE')
   35 FORMAT(' ITERATION ',I3,' M-ORTHONORMALISATION')
   57 FORMAT(' ITERATION ',I3,' TEST SUR LES ANGLES ENTRE VECTEURS')
   61 FORMAT(' ITERATION ',I3,' TOUS LES ANGLES SUPERIEURS AU SEUIL')
   62 FORMAT(' ITERATION ',I3,' ANALYSE DE RAYLEIGHT-RITZ SUR L ESPACE',
     +       ' ITERE')
   83 FORMAT(' ITERATION ',I3,' CALCUL ABANDONNE . NOMBRE D''ITERATIONS'
     +      ,' INSUFFISANT . VVPR EST PERDUE'/)
   89 FORMAT(' ITERATION',I3,' CONVERGENCE REALISEE')
   90 FORMAT(/' VALEURS PROPRES CALCULEES : '/1X,25('-')/
     +     4(I4,' : ',G14.6))
   91 FORMAT(' %% ERREUR SSPHMR : RAIDEUR NON INVERSIBLE APRES ',
     +       '10 ESSAIS '/)
C ----------------------------------------------------------------------
C INITIALISATION DES SEUILS DE PRECISION OU CONVERGENCES
C RTOL EST LA TOLERANCE DE CONVERGENCE DES VALEURS PROPRES
C ----------------------------------------------------------------------
      NIVEAU=3
      NN=NC*N
      EPS=1.E-06
C      FAST=5.E-05      OPTIM
C      SCALE=1.E+30     OPTIM
      RTOL=5.E-04
      TRANSL=1.E-4
      ALPHA=0.5
      IPASS=0
C ************
C * ETAPE 1  * CALCUL DU SS-ESPACE X0 DE DEPART (NC VECTEURS)
C ************
      IF (IABS(IMPRE).GE.4) WRITE (IMPRIM,100) INITXO
      II=0
      J=INITXO+1
      GOTO (1,2,3,4,5,6),J
C
C   INITX0=1 : METHODE BATHE
C   ------------------------
    2 DO 10  I=1,NHYP
         II=II+I
         MO=ADRA(II)
         IPAGE=MO/LPAGE+1
         MOB=ADRB(II)
         IBPAGE=MOB/LPAGE+1
         CALL LECDIR(NFA1P,IPAGE,A)
         CALL LECDIR(NFHYMB,IBPAGE,B)
         IB=(I-1)*NSMA
         DO 10 I1=1,NSMA
            IBB=IB+I1
            IF ( IBB .GT. N ) GO TO 10
            V(IBB)=ABS(B(I1,I1)/A(I1,I1))
            VP(1,IBB)=B(I1,I1)
   10 CONTINUE
   11 IF ( LNOBL .GT. 0 ) THEN
         DO 15  I=1,LNOBL
            IL=NODLB(I)
            V(IL)=0.
   15    CONTINUE
      END IF
C
C     INITIALISATION A ZERO DES AUTRES COLONNES
C     -----------------------------------------
      DO 16 J=2,NC
         DO 16 I=1,N
            VP(J,I)=0.
   16 CONTINUE
C
C   ON CHOISIT PARMI LES VECTEURS DE BASE CEUX QUI ONT LES MEILLEURS
C   COEFFICIENTS DE RAILEIGH
      DO 17 J=2,NC
         RT=0.
         DO 18 I=1,N
            IF( V(I).LT.RT) GOTO 18
            RT=V(I)
            IJ=I
   18    CONTINUE
         V(IJ)=0.
         VP(J,IJ)=1.
   17 CONTINUE
      GOTO 1
C
C  INITX0=2
    3 CALL  ALEAR(3,N*NC,VP)
      GOTO 1
C
C  INITX0=3
    4 CALL ALEAR(7,N*NC,VP)
      GOTO 1
C
C  INITX0=4
    5 CALL ALEAR(11,N*NC,VP)
      GOTO 1
C
C  INITX0=5  : ARRET DU TRAITEMENT
    6 WRITE (IMPRIM,19)
      STOP
C    ***********
C    * ETAPE 2 *    ITERATIONS DE  SS-ESPACE
C    ***********
C    DEBUT DU TRAITEMENT : VP CONTIENT LES VECTEURS DE DEPART
    1 IF ( LNOBL .GT. 0 ) THEN
          DO 21 K1=1,LNOBL
             IL=NODLB(K1)
             DO 21  KK=1,NC
                VP(KK,IL)=0.
   21    CONTINUE
      END IF
C
C  ON PREPRARE LE CYCLE DES ITERATIONS . R=B(VP)
C  ---------------------------------------------
      CALL APBHMR(IPROFI,ADRB,A,VP,NC,NSMA,NHYP,LPAGE,NFHYMB,R,N)
C
C FACTORISATION DE A EN L*D*TL
C ----------------------------
      IF(IFACTO.NE.0) GOTO 22
   25 CONTINUE
      NENTRE=0
      D1=1.D0
      D2=-TETATO
      CALL TRAHMR(D1,D2,NHYP,NSMA,LPAGE,NBPAGE,IPROFI,ADRA,ADRB,A,B,
     +            NFA1P,NFHYMB,NFA2P,ADRA)
      CALL CROH1R(ADRA,A,B,C,C1,DIAG,NSMA,NHYP,NFA2P,EPS,NENTRE,NRETOU
     +           ,LPAGE,LDIAG,DIAGB)
      IF(NRETOU .EQ. 0) GOTO 22
      IPASS=IPASS + 1
      IF ( IPASS .EQ. 10) THEN
         WRITE (IMPRIM,91)
         STOP
      END IF
      TETATO = TETATO * (1. + TRANSL)
      IF ( TETATO .EQ. 0. ) TETATO=1.
      GOTO 25
C
C  INITIALISATION
   22 DO 26  I=1,NC
         D(I)=0.
         EIGV(I)=0.
   26 CONTINUE
      NITEM=NOSTRA
      IF(NOSTRA.GT.0) GOTO 27
C
C  STRATEGIE AUTOMATIQUE
      NITEM=25
      MANAG(1)=1
      MANAG(2)=3
      MANAG(3)=1
      MANAG(4)=1
      MANAG(5)=4
      MANAG(6)=1
      MANAG(7)=1
      MANAG(8)=4
      DO 28 I=9 , NITEM
   28 MANAG(I)=5
      GOTO 29
C
C STRATEGIE DE L UTILISATEUR
   27 DO 30 I=1 , NITEM
         IF(MANAG(I).LE.0.OR.MANAG(I).GT.5) MANAG(I)=5
   30 CONTINUE
      MANAG(NITEM)=5
   29 IF(IABS(IMPRE).GE.4) WRITE (IMPRIM,31) NITEM,(I,MANAG(I),I=1,
     +   NITEM)
      K=0
C
C STRATEGIE DIRIGEE PAR MANAG
C
   82 K=K+1
      IF(MANAG(K).GE.5) GOTO 32
C //////////////////////////////////////////////////////////////////////
C 1:ITERATION SUMULTANEE SIMPLE
C //////////////////////////////////////////////////////////////////////
      IF(IABS(IMPRE).GE.3) WRITE (IMPRIM,33) K
      CALL DRCRHR(ADRA,A,C,C1,R,NSMA,NHYP,NC,NFA2P,0,
     +            NIVEAU,0,M,M,LPAGE,NN,DIAG,LDIAG,N)
      CALL TRTATA(R,VP,NC*N)
      IF(MANAG(K).EQ.1.OR.MANAG(K).EQ.4) GOTO 36
C //////////////////////////////////////////////////////////////////////
C   2:ITERATION SIMULTANEE AVEC B ORTHONORMALISATION+VALEURS PROPRES
C   3:IDEM MAIS SANS CALCUL DES VALEURS PROPRES
C //////////////////////////////////////////////////////////////////////
   60 IF(IABS(IMPRE).GE.3) WRITE (IMPRIM,35) K
      CALL ORTHMR(N,ADRB,B,IPROFI,VV4,NCI,VP,NC,V,W,EIGV,R,
     +            NSMA,NHYP,LPAGE,NFHYMB)
      IF(MANAG(K).NE.3) GOTO 40
C
C SI MANAG(K)=3 SAUT DU CALCUL DES VALEURS PROPRES
      CALL TRTATA(R,VP,NC*N)
      GOTO 36
   40 DO 37 J=1,N
         DO 37 I=1,NC
            VP(I,J)=0.
   37 CONTINUE
C
C  CALCUL DE L*R
C
      I2=0
      DO 38 I=1,NHYP
         I22=I2
         IJ=I*(I-1)/2+I
C         MA=ADRA(IJ)    OPTIM
         IAPAGE=ADRA(IJ)/LPAGE+1
         CALL LECDIR(NFA2P,IAPAGE,A)
         DO 39 I1=1,NSMA
            I2=I2+1
            DO 41 IL=1,NC
   41       VP(IL,I2)=VP(IL,I2)+R(IL,I2)
            IF(I1 .EQ. NSMA) GOTO 39
            I11=I1+1
            I3=1+I2
            DO 42 J=I11,NSMA
               S=A(I1,J)
               DO 43 IL=1,NC
   43          VP(IL,I2)=VP(IL,I2)+S*R(IL,I3)
               I3=I3+1
   42       CONTINUE
   39    CONTINUE
         IF(I.EQ.NHYP) GOTO 38
         II=I+1
         DO 44 J=II,NHYP
            IJ=J*(J-1)/2+I
            MA=ADRA(IJ)
            IF (MA.EQ.0) GOTO 44
            IAPAGE=MA/LPAGE+1
            CALL LECDIR(NFA2P,IAPAGE,A)
            I2=I22
            I33=(J-1)*NSMA
            DO 45 I1=1,NSMA
               I3=I33
               I2=I2+1
               DO 45 J1=1,NSMA
                  S=A(I1,J1)
                  I3=I3+1
                  DO 46 IL=1,NC
   46             VP(IL,I2)=VP(IL,I2)+S*R(IL,I3)
   45       CONTINUE
   44    CONTINUE
   38 CONTINUE
C
C CALCUL DE (D*L*R,L*R)
C
      DO 47 J=1,NC
         S=0.
         DO 48 I=1,LDIAG
   48    S=S+DIAG(I)*VP(J,I)**2
         EIGV(J)=S
   47 CONTINUE
      IF(LDIAG .GE. N) GOTO 50
C TOUS LES ELTS DIAGONAUX NE SONT PAS EN M.C.
      NN1=N-LDIAG
      LL=LDIAG
      NN1=NN1/NSMA
      IN=NHYP-NN1
      II=(IN+1)*IN/2
      IN1=IN+1
      DO 92 L=IN1,NHYP
         II=II+L
         IPAGE=ADRA(II)/LPAGE + 1
         CALL LECDIR(NFA2P,IPAGE,A)
         DO 94 J=1,NC
            S=0.
            DO 95 I=1,NSMA
               LI=LL+I
   95       S=S + A(I,I)*VP(J,LI)**2
            EIGV(J)=EIGV(J) + S
   94    CONTINUE
   92 LL=LL+NSMA
C
C  REORDONNANCEMENT DES VALEURS ET VECTEURS PROPRES DE R DANS VP
C
   50 CALL ORDRER(EIGV,MUTA,NC)
      DO 52 I=1,NC
         IL=MUTA(I)
         DO 53 J=1,N
            VP(I,J)=R(IL,J)
   53 CONTINUE
   52 CONTINUE
C
C D CONTIENT LES VALEURS PROPRES DE LITERATION PRECEDENTE
C ------------------------------------------------------
      DO 54 I=1,NC
   54 D(I)=EIGV(I)
C
C  ON PREPRARE L'ETAPE SUIVANTE:R=B*VP
   36 IF(IMPRE.LT.-3) CALL IMPVPR(VP,N,NC)
      CALL APBHMR(IPROFI,ADRB,A,VP,NC,NSMA,NHYP,LPAGE,NFHYMB,R,N)
      IF (MANAG(K).NE.4) GOTO 55
C //////////////////////////////////////////////////////////////////////
C  4: TEST SUR LES ANGLES (VP(1),VP(I))>ALPHA PAS DE B-ORTHONORMALISAT
C //////////////////////////////////////////////////////////////////////
      IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,57) K
      T=0.
      DO 56 I=1,N
   56 T=T+VP(1,I)*R(1,I)
      DO 58 I=2,NC
         S=0.
         U=0.
         DO 59 J=1,N
            S=S+VP(1,J)*R(I,J)
   59    U=U+VP(I,J)*R(I,J)
         U=SQRT(U*T)
         ANGLE =1-ABS(S/U)
         IF ( ANGLE .GE. ALPHA ) GOTO 58
         MANAG(K)=3
         GOTO 60
   58 CONTINUE
      IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,61) K
      GOTO 55
C //////////////////////////////////////////////////////////////////////
C  5:ANALYSE DE RAYLEIGH-RITZ SUR L ESPACE ITERE
C //////////////////////////////////////////////////////////////////////
   32 IF (IABS(IMPRE).GE.3) WRITE (IMPRIM,62) K
      CALL TRTATA(R,VP,NC*N)
      CALL DRCRHR(ADRA,A,C,C1,VP,NSMA,NHYP,NC,NFA2P,0,
     +            NIVEAU,0,M,M,LPAGE,NN,DIAG,LDIAG,N)
      DO 63 I=1,NC
         DO 64 J=1,I
            S=0.
            DO 65 L=1,N
               S=S+R(J,L)*VP(I,L)
   65       CONTINUE
            AR(J,I)=S
            AR(I,J)=S
   64    CONTINUE
   63 CONTINUE
      CALL APBHMR(IPROFI,ADRB,A,VP,NC,NSMA,NHYP,LPAGE,NFHYMB,R,N)
      DO 66 I=1,NC
         DO 67 J=1,I
            S=0.
            DO 68 L=1,N
               S=S+R(J,L)*VP(I,L)
   68       CONTINUE
            BR(I,J)=S
            BR(J,I)=S
   67    CONTINUE
   66 CONTINUE
C
C      RESOLUTION DU PROBLEME PROJETE AR(X)=L*BR(X)
C      --------------------------------------------
      IMPRS = IMPRE
      IMPRE = MAX(ABS(IMPRE)-5,0)
      CALL JACOBR(AR,BR,VEC,EIGV,NC,RTOL,ERVL)
      IMPRE = IMPRS
      CALL ORDRER(EIGV,MUTA,NC)
      IF(IABS(IMPRE) .GE.4) WRITE (IMPRIM,90) (I,EIGV(I),I=1,NC)
      DO 70 I=1,NC
         IMA=MUTA(I)
         DO 71 J=1,NC
   71    AR(J,I)=VEC(J,IMA)
   70 CONTINUE
C
C CALCUL DS  VECTEURS PROPRES :  XK=(XK + 1BARRE)*QK + 1
C         I E  : R=VP*AR
      DO 72 I=1,N
         DO 73 J=1,NC
            S=0.
            DO 74 L=1,NC
               S=S + VP(L,I)*AR(L,J)
   74       CONTINUE
            R(J,I)=S
   73    CONTINUE
   72 CONTINUE
      CALL ORTHMR(N,ADRB,B,IPROFI,VV4,NCI,R,NC,V,W,EIGV,VP,
     +            NSMA,NHYP,LPAGE,NFHYMB)
C
C     TEST DE CONVERGENCE
C     -------------------
      DO 75 I=1,NROOT
         S=ABS(EIGV(I))
         IF(S .LT. 1.E-30) GOTO 75
         T=ABS(EIGV(I)-D(I))/S
         IF(T .GT. RTOL) GOTO 76
   75 CONTINUE
      GOTO 77
C
C     PREPARATION DE L ETAPE SUIVANTE
C     -------------------------------
   76 DO 78 I=1,NC
         D(I)=EIGV(I)
   78 CONTINUE
      IF(LNOBL .LE. 0) GOTO 79
      DO 80 K1=1,LNOBL
         IL=NODLB(K1)
         DO 81 KK=1,NC
   81    VP(KK,IL)=0.
   80 CONTINUE
   79 CALL APBHMR(IPROFI,ADRB,A,VP,NC,NSMA,NHYP,LPAGE,NFHYMB,R,N)
C
C     LIMITATION DES ITERATIONS
C
   55 IF(K .LT. NITEM) GOTO 82
      WRITE (IMPRIM,83) NITEM
      STOP
   77 CONTINUE
C
C     TRANSPOSITION DU TABLEAU DES VECTEURS PROPRES
C     ---------------------------------------------
      LAUX  = NC * N
      CALL ATAR(NC,N,VP,R)
      CALL TRTATA(R,VP,LAUX)
C
C     REORDONNER ET TRANSLATER LES VALEURS PROPRES
C     ---------- LES  VECTEURS PROPRES -----------
      CALL REORDR(EIGV,VP,NC,N,1,-TETATO)
C
C     IMPRESSIONS DIVERSES
C     --------------------
      IF(IABS(IMPRE) .LT. 4)  RETURN
      WRITE (IMPRIM,89) K
      WRITE (IMPRIM,90) (I,EIGV(I),I=1,NC)
      END
