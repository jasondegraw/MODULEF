      SUBROUTINE NUMTET(TABSUP,REFP,ARETE,FACE,IEL,N,NUMERO,MAT,XYZG,
     +                  NCGEL,ELEM,NE,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER OU RETROUVER LES NUMEROS GLOBAUX ( SP DE COLIB2 1989 )
C     ---   POUR LE TETRAEDRE IEL
C     IN : TABSUP : LES ELEMENTS GROSSIERS
C     --   IEL    : NUMERO DE L'ELEMENT TRAITE
C          REFP   : REFERENCE DES POINTS GROSSIERS
C          ARETE  : TABLEAU DES ARETES DE IEL
C                   REFERENCE , DECOUPE , LISTE DES SOMMETS
C          FACE   : TABLEAU DES FACES DE IEL
C                   REFERENCE , LISTE DES SOMMETS
C          N      : PARAMETRE DE DECOUPE
C          NUMERO : PREMIER NUMERO DE POINT DISPONIBLE
C          NE     : NOMBRE D'ELEMENTS DEJA GENERES
C     OUT :
C     ---  ELEM(36,*) : DESCRIPTION DES ELEMENTS
C          NE         : NOMBRE D'ELEMENTS GENERES
C          NUMERO     : CF CI-DESSUS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER TABSUP(11,*),REFP(*),ARETE(6,*),FACE(4,*)
      REAL    XYZG(3,*)
      INTEGER IS(4),REFPO(4),REFAR(6),REFFA(4)
      INTEGER MAT(1:3,0:N+1,0:N+1,0:N+1),ELEM(36,*),NCGEL(*)
C
      DO 1 L=1,3
         DO 1 I=0,N+1
            DO 1 J=0,N+1
               DO 1 K=0,N+1
                  MAT(L,I,J,K) = 0
    1 CONTINUE
C
      NEL = (N+1)**3
      DO 2 J=1,NEL
         DO 2 I=1,36
            ELEM(I,NE+J) = 0
    2 CONTINUE
C
      IELEM = IEL
      IEL   = 1
      NCGE = TABSUP(1,IEL)
      IF ( NCGE .NE. 5 ) THEN
         PRINT *,' %% NUMTET : ERREUR CAR CODE ',NCGE,' DIFFERENT DE 5'
      END IF
C     ----------------------------------------------------------------
C     ---  LE TETRAEDRE   --------------------------------------------
C     ----------------------------------------------------------------
C     DEFINITION DE MAT :
C     -----------------  MAT(1,I,J,K) : NUMERO GLOBAL DU POINT
C                        MAT(2,I,J,K) : PROVENANCE :   1 : POINT ,
C                               2 : ARETE , 3 : FACE , 4 INTERNE
C                        MAT(3,I,J,K) : NUMERO DE L'ITEM DE PROVENANCE
C     ----------------------------------------------------------------
      DO 3 I=1,4
         IS(I) = TABSUP(3+I,IEL)
    3 CONTINUE
C     ---------   REMPLIR LA MATRICE MAT  --------
C
C     ---   LES 4 COINS :
C
      MAT(1,0,0,0)     = IS(1)
      MAT(2,0,0,0)     = 1
      MAT(3,0,0,0)     = 1
      MAT(1,N+1,0,0)   = IS(2)
      MAT(2,N+1,0,0)   = 1
      MAT(3,N+1,0,0)   = 2
      MAT(1,0,N+1,0)   = IS(3)
      MAT(2,0,N+1,0)   = 1
      MAT(3,0,N+1,0)   = 3
      MAT(1,0,0, N+1)  = IS(4)
      MAT(2,0,0, N+1)  = 1
      MAT(3,0,0, N+1)  = 4
C     ---   LES NUMEROS PHYSIQUES :
      NDSDE = TABSUP(3,IEL)
      DO 4 I=1,4
         REFPO(I) = REFP(IS(I))
    4 CONTINUE
      DO 5 I=1,6
         REFAR(I) = ARETE(I,1)
    5 CONTINUE
      DO 6 I=1,4
         REFFA(I) = FACE(I,1)
    6 CONTINUE
C
C     ---   LES 6 ARETES ( DANS LEUR ORDRE ) :
C
      DO 11 I=1,N
         MAT(1,I,0,0) = ARETE(1,2+I)
         MAT(2,I,0,0) = 2
         MAT(3,I,0,0) = 1
   11 CONTINUE
C
      DO 12 I=N,1,-1
         J = N+1-I
CX         MAT(1,I,J,0) = ARETE(2,2+I)
         MAT(1,I,J,0) = ARETE(2,2+J)
         MAT(2,I,J,0) = 2
         MAT(3,I,J,0) = 2
   12 CONTINUE
C
      DO 13 J=1,N
         I = N+1-J
         MAT(1,0,J,0) = ARETE(3,2+I)
         MAT(2,0,J,0) = 2
         MAT(3,0,J,0) = 3
   13 CONTINUE
C
      DO 14 K=1,N
         MAT(1,0,0,K) = ARETE(4,2+K)
         MAT(2,0,0,K) = 2
         MAT(3,0,0,K) = 4
   14 CONTINUE
C
      DO 15 K=1,N
         I = N+1-K
         MAT(1,I,0,K) = ARETE(5,2+K)
         MAT(2,I,0,K) = 2
         MAT(3,I,0,K) = 5
   15 CONTINUE
C
      DO 16 K=1,N
         J = N+1-K
         MAT(1,0,J,K) = ARETE(6,2+K)
         MAT(2,0,J,K) = 2
         MAT(3,0,J,K) = 6
   16 CONTINUE
C
C      ---   LES 4 FACES ( DANS LEUR ORDRE ) :
C
      NLIG = N - 1
C      ---   FACE 1 :
      NBRE = N - 1
      NUM = 2
      INDI = 1
      DO 21 KLIG=1,NLIG
         DO 31 J=1,NBRE
            I = INDI
            MAT(1,I,J,0) = FACE(1,NUM)
            MAT(2,I,J,0) = 3
            MAT(3,I,J,0) = 1
            NUM = NUM + 1
   31    CONTINUE
         INDI = INDI + 1
         NBRE = NBRE - 1
   21 CONTINUE
C     ---   FACE 2 :
      NBRE = N - 1
      NUM = 2
      INDJ = 1
      DO 22 KLIG=1,NLIG
         DO 32 K=1,NBRE
            J = INDJ
            MAT(1,0,J,K) = FACE(2,NUM)
            MAT(2,0,J,K) = 3
            MAT(3,0,J,K) = 2
            NUM = NUM + 1
   32    CONTINUE
         INDJ = INDJ + 1
         NBRE = NBRE - 1
   22 CONTINUE
C     ---   FACE 3 :
      NBRE = N - 1
      NUM = 2
      INDK = 1
      DO 23 KLIG=1,NLIG
         DO 33 I=1,NBRE
            K = INDK
            MAT(1,I,0,K) = FACE(3,NUM)
            MAT(2,I,0,K) = 3
            MAT(3,I,0,K) = 3
            NUM = NUM + 1
   33    CONTINUE
         INDK = INDK + 1
         NBRE = NBRE - 1
   23 CONTINUE
C     ---   FACE 4 :
      NBRE = N - 1
      NUM = 2
      INDK = 1
      INDJ = 1
      DO 24 KLIG=1,NLIG
         INDI = N - KLIG
         DO 34 IN=1,NBRE
            K = INDK
            I = INDI
            J = INDJ
            MAT(1,I,J,K) = FACE(4,NUM)
            MAT(2,I,J,K) = 3
            MAT(3,I,J,K) = 4
            NUM = NUM + 1
            INDJ = INDJ + 1
            INDI = INDI - 1
   34    CONTINUE
         INDJ = 1
         INDK = INDK + 1
         NBRE = NBRE - 1
   24 CONTINUE
C           ----------------------------------
C           ---    LES POINTS INTERNES     ---
C           ----------------------------------
      NLIG = N - 2
      NBRE = N - 2
      NBRS = N - 2
C      NUM  = 1      OPTIM
      INDJ = 1
      INDK = 1
      DO 100 KFA=1,N-2
         DO 101 KLIG=1,NLIG
            DO 102 I=1,NBRE
               J = INDJ
               K = INDK
               MAT(1,I,J,K) = NUMERO
               CALL TETINT(N,XYZG,NUMERO,MAT,I,J,K,IMPRE)
               MAT(2,I,J,K) = 4
               MAT(3,I,J,K) = IEL
C               NUM = NUM + 1
               NUMERO = NUMERO + 1
  102       CONTINUE
            INDJ = INDJ + 1
            NBRE = NBRE - 1
  101    CONTINUE
         INDJ = 1
         INDK = INDK + 1
         NBRS = NBRS - 1
         NBRE = NBRS
  100 CONTINUE
C     -------------------------------------------------------
C        DECOUPAGE DE L'ELEMENT :
C     -------------------------------------------------------
      CALL DECTET(IELEM,MAT,N,NDSDE,REFPO,REFAR,REFFA,NCGEL,ELEM,
     +            XYZG,NE)
C
      IEL = IELEM
      END
