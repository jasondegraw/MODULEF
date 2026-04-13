      SUBROUTINE NUMHEX(TABSUP,REFP,ARETE,FACE,IEL,N1,N2,N3,NUMERO,MAT,
     +                  XYZG,NCGEL,ELEM,NE,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER OU RETROUVER LES NUMEROS GLOBAUX ( SP DE COLIB2 1989 )
C     ---   POUR L'HEXAEDRE IEL
C     IN : TABSUP : LES ELEMENTS GROSSIERS
C     --   IEL    : NUMERO DE L'ELEMENT TRAITE
C          REFP   : REFERENCE DES POINTS GROSSIERS
C          ARETE  : TABLEAU DES ARETES DE IEL
C                   REFERENCE , DECOUPE , LISTE DES SOMMETS
C          FACE   : TABLEAU DES FACES DE IEL
C                   REFERENCE , LISTE DES SOMMETS
C          N1,N2  : PARAMETRES DE DECOUPE ( TRIANGLE, QUADRANGLE )
C          NUMERO : PREMIER NUMERO DE POINT DISPONIBLE
C          NE     : NOMBRE D'ELEMENTS DEJA GENERES
C     OUT :
C     ---  ELEM(36,*) : DESCRIPTION DES ELEMENTS
C          NE         : NOMBRE D'ELEMENTS GENERES
C          NUMERO     : CF CI-DESSUS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER TABSUP(11,*),REFP(*),ARETE(12,*),FACE(6,*)
      REAL    XYZG(3,*)
      INTEGER IS(8),REFPO(8),REFAR(12),REFFA(6)
      INTEGER MAT(1:3,0:N1+1,0:N2+1,0:N3+1),ELEM(36,*),NCGEL(*)
C
      N1P1 = N1 + 1
      N2P1 = N2 + 1
      N3P1 = N3 + 1
      DO 1 L=1,3
         DO 1 I=0,N1P1
            DO 1 J=0,N2P1
               DO 1 K=0,N3P1
                  MAT(L,I,J,K) = 0
    1 CONTINUE
C
      NEL = (N3P1)*(N2P1)*(N1P1)
      DO 2 J=1,NEL
         DO 2 I=1,36
            ELEM(I,NE+J) = 0
    2 CONTINUE
C
      IELEM = IEL
      IEL   = 1
      NCGE = TABSUP(1,IEL)
      IF ( NCGE .NE. 7 ) THEN
         PRINT *,' %% NUMHEX : ERREUR CAR CODE ',NCGE,' DIFFERENT DE 7'
      END IF
C     ----------------------------------------------------------------
C     ---  L'HEXAEDRE     --------------------------------------------
C     ----------------------------------------------------------------
C     DEFINITION DE MAT :
C     -----------------  MAT(1,I,J,K) : NUMERO GLOBAL DU POINT
C                        MAT(2,I,J,K) : PROVENANCE :   1 : POINT ,
C                               2 : ARETE , 3 : FACE , 4 INTERNE
C                        MAT(3,I,J,K) : NUMERO DE L'ITEM DE PROVENANCE
C     ----------------------------------------------------------------
      DO 3 I=1,8
         IS(I) = TABSUP(3+I,IEL)
    3 CONTINUE
C     ---------   REMPLIR LA MATRICE MAT  --------
C
C     ---   LES 8 COINS :
C
      MAT(1,0,0,0)          = IS(1)
      MAT(2,0,0,0)          = 1
      MAT(3,0,0,0)          = 1
      MAT(1,N1P1,0,0)       = IS(2)
      MAT(2,N1P1,0,0)       = 1
      MAT(3,N1P1,0,0)       = 2
      MAT(1,N1P1,N2P1,0)    = IS(3)
      MAT(2,N1P1,N2P1,0)    = 1
      MAT(3,N1P1,N2P1,0)    = 3
      MAT(1,0,N2P1,0)       = IS(4)
      MAT(2,0,N2P1,0)       = 1
      MAT(3,0,N2P1,0)       = 4
      MAT(1,0,0,N3P1)       = IS(5)
      MAT(2,0,0,N3P1)       = 1
      MAT(3,0,0,N3P1)       = 5
      MAT(1,N1P1,0,N3P1)    = IS(6)
      MAT(2,N1P1,0,N3P1)    = 1
      MAT(3,N1P1,0,N3P1)    = 6
      MAT(1,N1P1,N2P1,N3P1) = IS(7)
      MAT(2,N1P1,N2P1,N3P1) = 1
      MAT(3,N1P1,N2P1,N3P1) = 7
      MAT(1,0,N2P1,N3P1)    = IS(8)
      MAT(2,0,N2P1,N3P1)    = 1
      MAT(3,0,N2P1,N3P1)    = 8
C     ---   LES NUMEROS PHYSIQUES :
      NDSDE = TABSUP(3,IEL)
      DO 4 I=1,8
         REFPO(I) = REFP(IS(I))
    4 CONTINUE
      DO 5 I=1,12
         REFAR(I) = ARETE(I,1)
    5 CONTINUE
      DO 6 I=1,6
         REFFA(I) = FACE(I,1)
    6 CONTINUE
C
C     ---   LES 12 ARETES ( DANS LEUR ORDRE ) :
C
      DO 11 I=1,N1
         MAT(1,I,0,0) = ARETE(1,2+I)
         MAT(2,I,0,0) = 2
         MAT(3,I,0,0) = 1
   11 CONTINUE
C
      DO 12 J=1,N2
         MAT(1,N1P1,J,0) = ARETE(2,2+J)
         MAT(2,N1P1,J,0) = 2
         MAT(3,N1P1,J,0) = 2
   12 CONTINUE
C
      DO 13 J=1,N1
         I = N1P1-J
         MAT(1,J,N2P1,0) = ARETE(3,2+I)
         MAT(2,J,N2P1,0) = 2
         MAT(3,J,N2P1,0) = 3
   13 CONTINUE
C
      DO 14 K=1,N2
         I = N2P1-K
         MAT(1,0,K,0) = ARETE(4,2+I)
         MAT(2,0,K,0) = 2
         MAT(3,0,K,0) = 4
   14 CONTINUE
C
      DO 15 K=1,N3
         MAT(1,0,0,K) = ARETE(5,2+K)
         MAT(2,0,0,K) = 2
         MAT(3,0,0,K) = 5
   15 CONTINUE
C
      DO 16 K=1,N3
         MAT(1,N1P1,0,K) = ARETE(6,2+K)
         MAT(2,N1P1,0,K) = 2
         MAT(3,N1P1,0,K) = 6
   16 CONTINUE
C
      DO 17 K=1,N3
         MAT(1,N1P1,N2P1,K) = ARETE(7,2+K)
         MAT(2,N1P1,N2P1,K) = 2
         MAT(3,N1P1,N2P1,K) = 7
   17 CONTINUE
C
      DO 18 K=1,N3
         MAT(1,0,N2P1,K) = ARETE(8,2+K)
         MAT(2,0,N2P1,K) = 2
         MAT(3,0,N2P1,K) = 8
   18 CONTINUE
C
      DO 19 I=1,N1
         MAT(1,I,0,N3P1) = ARETE(9,2+I)
         MAT(2,I,0,N3P1) = 2
         MAT(3,I,0,N3P1) = 9
   19 CONTINUE
C
      DO 110 J=1,N2
         MAT(1,N1P1,J,N3P1) = ARETE(10,2+J)
         MAT(2,N1P1,J,N3P1) = 2
         MAT(3,N1P1,J,N3P1) = 10
  110 CONTINUE
C
      DO 111 J=1,N1
         I = N1P1-J
         MAT(1,J,N2P1,N3P1) = ARETE(11,2+I)
         MAT(2,J,N2P1,N3P1) = 2
         MAT(3,J,N2P1,N3P1) = 11
  111 CONTINUE
C
      DO 112 K=1,N2
         J = N2P1-K
         MAT(1,0,K,N3P1) = ARETE(12,2+J)
         MAT(2,0,K,N3P1) = 2
         MAT(3,0,K,N3P1) = 12
  112 CONTINUE
C
C      ---   LES 6 FACES ( DANS LEUR ORDRE ) :
C
C      ---   FACE 1 :
      NUM  = 2
      DO 21 I=1,N1
         DO 31 J=1,N2
            MAT(1,I,J,0) = FACE(1,NUM)
            MAT(2,I,J,0) = 3
            MAT(3,I,J,0) = 1
            NUM = NUM + 1
   31    CONTINUE
   21 CONTINUE
C     ---   FACE 2 :
      NUM = 2
      DO 22 J=1,N2
         DO 32 K=1,N3
            MAT(1,0,J,K) = FACE(2,NUM)
            MAT(2,0,J,K) = 3
            MAT(3,0,J,K) = 2
            NUM = NUM + 1
   32    CONTINUE
   22 CONTINUE
C     ---   FACE 3 :
      NUM = 2
      DO 23 K=1,N3
         DO 33 I=1,N1
            MAT(1,I,0,K) = FACE(3,NUM)
            MAT(2,I,0,K) = 3
            MAT(3,I,0,K) = 3
            NUM = NUM + 1
   33    CONTINUE
   23 CONTINUE
C     ---   FACE 4 :
      NUM  = 2
      DO 24 J=1,N2
         DO 34 I=1,N1
            MAT(1,I,J,N3P1) = FACE(4,NUM)
            MAT(2,I,J,N3P1) = 3
            MAT(3,I,J,N3P1) = 4
            NUM = NUM + 1
   34    CONTINUE
   24 CONTINUE
C     ---   FACE 5 :
      NUM = 2
      DO 25 K=1,N3
         DO 35 J=1,N2
            MAT(1,N1P1,J,K) = FACE(5,NUM)
            MAT(2,N1P1,J,K) = 3
            MAT(3,N1P1,J,K) = 5
            NUM = NUM + 1
   35    CONTINUE
   25 CONTINUE
C     ---   FACE 6 :
      DO 26 K=1,N3
         NUM = 1 + K * N1
         DO 36 I=1,N1
            MAT(1,I,N2P1,K) = FACE(6,NUM)
            MAT(2,I,N2P1,K) = 3
            MAT(3,I,N2P1,K) = 6
            NUM = NUM - 1
   36    CONTINUE
   26 CONTINUE
C           ----------------------------------
C           ---    LES POINTS INTERNES     ---
C           ----------------------------------
      DO 100 K=1,N3
         DO 101 J=1,N2
            DO 102 I=1,N1
               MAT(1,I,J,K) = NUMERO
               CALL HEXINT(N1,N2,N3,XYZG,NUMERO,MAT,I,J,K,IMPRE)
               MAT(2,I,J,K) = 4
               MAT(3,I,J,K) = IEL
               NUMERO = NUMERO + 1
  102       CONTINUE
  101    CONTINUE
  100 CONTINUE
C     -------------------------------------------------------
C        DECOUPAGE DE L'ELEMENT :
C     -------------------------------------------------------
      CALL DECHEX(IELEM,MAT,N1,N2,N3,NDSDE,REFPO,REFAR,REFFA,NCGEL,
     +            ELEM,XYZG,NE)
C
      IEL = IELEM
      END
