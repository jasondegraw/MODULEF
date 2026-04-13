      SUBROUTINE NBNINT(NTYELM,NDIM,MAIC,MAID,MAIG,MAIJ,MAIK,NNN1,NTRIA,
     +                  NTQUA,NTAB,NSAMSO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TROUVER LE NOMBRE DE NOEUDS SUR UNE ARETE NN1
C  ---           LE NOMBRE DE NOEUDS INTERNES D UN TRIANGLE
C                LE NOMBRE D NOEUDS INTERNES D UN QUADRANGLE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES D ENTREE :
C  -----------------------
C  NTYELM : NOMBRE DE TYPES D ELEMENTS
C  MAIC,D,G,J,K  : TABLEAUX DE LA SD MAIL ( CF BROCHURE 2 )
C  LES PARAMETRES DE SORTIE :
C  ------------------------
C  NNN1 : NOMBRE DE NOEUDS SUR UN SEGMENT
C  NTRIA(QUA)  : NOMBRE DE NOEUDS INTERNES D UN TRIANGLE (QUADRILATERE)
C  NTAB : TABLEAU NTAB(3,7) POUR LES ELEMETS TRIDIM
C         NTAB(I,J) : NOMBRE DE POINTS INTERNES DE LA J EME FACE
C         DE L ELEMENT DE CODE I-4
C         NTAB(I,7) = NOMBRE DE POINTS INTERNES A L ELEMENT DE CODE I-4
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU  INRIA  JUIN 1980
C  ...................................................................
      REAL MAIK
      DIMENSION NTAB(3,7),MAIC(*),MAID(*),MAIG(*),MAIJ(*),MAIK(*)
  500 FORMAT(' %% ERREUR NBNINT : TOUS LES SOMMETS NE SONT PAS NOEUDS')
  100 FORMAT(' %% ERREUR NBNINT : ELEMENT AYANT DES NOEUDS UNIQUEMENT',
     +       ' SUR UNE ARETE')
  200 FORMAT(' %%  ERREUR NBNINT : INCOMPATIBILITE ENTRE ELEMENTS',
     +       ' NNN1 DIFFERE')
  300 FORMAT(' %% ERREUR NBNINT : SEULE LA PREMIERE',
     +          ' FACE DE L ELEMENT A DES POINTS INTERNES')
  400 FORMAT(' %% ERREUR NBNINT : INCOMPATIBILITE',
     +           ' NOMBRE DE NOEUDS D UNE FACE TRIANGULAIRE')
C
      IMPRIM = IINFO('I')
      IJT    = 0
      IJQ    = 0
      NSAMSO = 0
C     -------------------------------
C     BOUCLE SUR LES TYPES D ELEMENTS
C     -------------------------------
      DO 1 I=1,NTYELM
           NCODE=MAIC(I)
           IF (NCODE.EQ.3 .OR. NCODE.EQ.5 .OR. NCODE.EQ.6) IJT=IJT+1
           IF (NCODE.EQ.4 .OR. NCODE.EQ.6 .OR. NCODE.EQ.7) IJQ=IJQ+1
C          NBRE DE NOEUDS
           NNO=MAID(I)
           IDMAIK=MAIJ(MAIG(I)+1)
           NSAMS=0
C
C          LES SOMMETS SONT DES NOEUDS?
C
           IPMAIK=IDMAIK+NDIM*NNO
C
C          COMPARER LES COORDONNES DU PREMIER NOEUD A CELLES DU
C          PREMIER POINT
           DO 20 J=1,NDIM
              IF(MAIK(IDMAIK+J).NE.MAIK(IPMAIK+J))GO TO 21
   20      CONTINUE
           GO TO 22
   21      IF(I.EQ.1)NSAMSO=1
           NSAMS=1
   22      IF(NSAMSO.EQ.NSAMS)GO TO 23
           WRITE (IMPRIM,500)
           STOP
   23      CONTINUE
           NSOM=1
           IF(NSAMSO.EQ.0)NSOM=NBSOME(NCODE)+1
           N1=0
           IF(NSOM.GT.NNO) GO TO 1
           DO 2 J=NSOM,NNO
C               RECHERCHE DES NOEUDS D ORDONNEE ZERO
                IF(MAIK(IDMAIK+(J-1)*NDIM+2).NE.0.) GO TO 3
                N1=N1+1
    2      CONTINUE
           WRITE (IMPRIM,100)
           STOP
    3      IF(I.EQ.1)NNN1=N1
           IF(NNN1.EQ.N1) GO TO 4
           WRITE (IMPRIM,200)
           STOP
    4      CONTINUE
           NTR1=0
           NTQU1=0
C          LES NOEUDS INTERNES AUX FACES
C          -----------------------------
           NSOM=NSOM+NNN1*NBARET(NCODE)
           IF(NSOM.GT.NNO) GO TO 1
           GO TO (1,1,111,112,5,5,9),NCODE
    5      CONTINUE
C
C          LES FACES TRIANGULAIRES
C          -----------------------
           DO 6 J=NSOM,NNO
C               RECHERCHE DES NOEUDS DE COTE NULLE
                IF(MAIK(IDMAIK+(J-1)*NDIM+3).NE.0.0)GO TO 7
                NTR1=NTR1+1
    6      CONTINUE
   13      WRITE (IMPRIM,300)
           STOP
    7      IF(IJT.EQ.1)NTRIA=NTR1
           IF(NTRIA.EQ.NTR1) GO TO (12,12,1,12,33,8,12),NCODE
   12      WRITE (IMPRIM,400)
           STOP
   33      NSOM=NSOM+NTRIA*4
           GO TO 1
C
C          LES NOEUDS INTERNES AUX ELEMENTS TRIDIM
C          ---------------------------------------
    8      NSOM=NSOM+NTRIA
           IND=1
           GO TO 10
    9      IND=3
   10      IF(NSOM.GT.NNO)GO TO 1
C
C          NOEUDS INTERNES AUX FACES QUADRANGULAIRES
C          -----------------------------------------
           DO 11 J= NSOM,NNO
                 IF(MAIK(IDMAIK+(J-1)*NDIM+IND).NE.0.)GO TO 14
                 NTQU1=NTQU1+1
   11      CONTINUE
           GO TO 13
   14      IF(IJQ.EQ.1)NTQUA=NTQU1
           IF(NTQUA.EQ.NTQU1)GO TO(12,12,12,1,12,115,116) , NCODE
           GO TO 12
C          LE PENTAEDRE
C          ------------
  115      NSOM=NSOM+NTRIA+3*NTQUA
           GO TO 1
C          L HEXAEDRE
C          -----------
  116      NSOM=NSOM+6*NTQUA
           GO TO 1
  111      NTR1 = NNO - NSOM  +1
           GO TO 7
  112      NTQU1 = NNO - NSOM  + 1
           GOTO 14
    1 CONTINUE
C
C     CONSTRUIRE LE TABLEAU NTAB
C     --------------------------
      IF( NCODE .LE. 4 .OR. NCODE .EQ. 10 .OR. NDIM .EQ. 2 ) RETURN
      DO 15 I=1,3
      DO 15 J=1,7
            NTAB(I,J)=0
   15 CONTINUE
      IF(NTRIA.EQ.0)GO TO 16
      DO 17 I=1,4
            NTAB(1,I)=NTRIA
   17 CONTINUE
      NTAB(2,1)=NTRIA
      NTAB(2,5)=NTRIA
   16 CONTINUE
      NTAB(NCODE-4,7)=NNO-NSOM + 1
      IF(NTQUA.EQ.0)RETURN
      DO 18 I=2,4
            NTAB(2,I)=NTQUA
   18 CONTINUE
      DO 19 I=1,6
            NTAB(3,I)=NTQUA
   19 CONTINUE
      END
