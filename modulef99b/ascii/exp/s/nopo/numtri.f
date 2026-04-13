      SUBROUTINE NUMTRI(TABSUP,REFP,ARETE,FACE,IEL,N1,NUMERO,MAT,
     +                  XYZG,NCGEL,ELEM,NE,NDIMES,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER OU RETROUVER LES NUMEROS GLOBAUX ( SP DE COLIB2 1989 )
C     ---   POUR LE TRIANGLE IEL
C     IN : TABSUP : LES ELEMENTS GROSSIERS
C     --   IEL    : NUMERO DE L'ELEMENT TRAITE
C          REFP   : REFERENCE DES POINTS GROSSIERS
C          ARETE  : TABLEAU DES ARETES DE IEL
C                   REFERENCE , DECOUPE , LISTE DES SOMMETS
C          FACE   : TABLEAU DES FACES DE IEL
C                   REFERENCE , LISTE DES SOMMETS
C          N1     : PARAMETRES DE DECOUPE
C          NUMERO : PREMIER NUMERO DE POINT DISPONIBLE
C          NE     : NOMBRE D'ELEMENTS DEJA GENERES
C     OUT :
C     ---  ELEM(36,*) : DESCRIPTION DES ELEMENTS
C          NE         : NOMBRE D'ELEMENTS GENERES
C          NUMERO     : CF CI-DESSUS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER TABSUP(11,*),REFP(*),ARETE(3,*),FACE(1,*)
      REAL    XYZG(3,*)
      INTEGER IS(3),REFPO(3),REFAR(3),REFFA(1)
      INTEGER MAT(1:3,0:N1+1,0:N1+1),ELEM(36,*),NCGEL(*)
C
      DO 1 L=1,3
         DO 1 I=0,N1+1
            DO 1 J=0,N1+1
               MAT(L,I,J) = 0
    1 CONTINUE
C
      NEL = (N1+1)**2
      DO 2 J=1,NEL
         DO 2 I=1,36
            ELEM(I,NE+J) = 0
    2 CONTINUE
C
      IELEM = IEL
      IEL   = 1
      NCGE = TABSUP(1,IEL)
      IF ( NCGE .NE. 3 ) THEN
         PRINT *,' %% NUMTRI : ERREUR CAR CODE ',NCGE,' DIFFERENT DE 3'
      END IF
C     ----------------------------------------------------------------
C     ---  LE TRIANGLE    --------------------------------------------
C     ----------------------------------------------------------------
C     DEFINITION DE MAT :
C     -----------------  MAT(1,I,J,K) : NUMERO GLOBAL DU POINT
C                        MAT(2,I,J,K) : PROVENANCE :   1 : POINT ,
C                               2 : ARETE , 3 : FACE , 4 INTERNE
C                        MAT(3,I,J,K) : NUMERO DE L'ITEM DE PROVENANCE
C     ----------------------------------------------------------------
      DO 3 I=1,3
         IS(I) = TABSUP(3+I,IEL)
    3 CONTINUE
C     ---------   REMPLIR LA MATRICE MAT  --------
C
C     ---   LES 3 COINS :
C
      MAT(1,0,0   )    = IS(1)
      MAT(2,0,0   )    = 1
      MAT(3,0,0   )    = 1
      MAT(1,N1+1,0)    = IS(2)
      MAT(2,N1+1,0)    = 1
      MAT(3,N1+1,0)    = 2
      MAT(1,0,N1+1)    = IS(3)
      MAT(2,0,N1+1)    = 1
      MAT(3,0,N1+1)    = 3
C     ---   LES NUMEROS PHYSIQUES :
      NDSDE = TABSUP(3,IEL)
      DO 4 I=1,3
         REFPO(I) = REFP(IS(I))
    4 CONTINUE
      DO 5 I=1,3
         REFAR(I) = ARETE(I,1)
    5 CONTINUE
      DO 6 I=1,1
         REFFA(I) = FACE(I,1)
    6 CONTINUE
C
C     ---   LES 3 ARETES ( DANS LEUR ORDRE ) :
C
      DO 11 I=1,N1
         MAT(1,I,0) = ARETE(1,2+I)
         MAT(2,I,0) = 2
         MAT(3,I,0) = 1
   11 CONTINUE
C
      DO 12 I=N1,1,-1
         J = N1+1-I
         MAT(1,I,J) = ARETE(2,2+J)
         MAT(2,I,J) = 2
         MAT(3,I,J) = 2
   12 CONTINUE
C
      DO 13 J=1,N1
         I = N1+1-J
         MAT(1,0,J) = ARETE(3,2+I)
         MAT(2,0,J) = 2
         MAT(3,0,J) = 3
   13 CONTINUE
C
C      ---   LA FACE :
C
      NLIG = N1 - 1
C      ---   FACE 1 :
      NBRE = N1 - 1
      NUM  = 2
      INDJ = 1
      DO 21 KLIG=1,NLIG
         DO 31 I=1,NBRE
            J = INDJ
            MAT(1,I,J) = FACE(1,NUM)
            MAT(2,I,J) = 3
            MAT(3,I,J) = 1
            NUM = NUM + 1
   31    CONTINUE
         INDJ = INDJ + 1
         NBRE = NBRE - 1
   21 CONTINUE
C     -------------------------------------------------------
C        DECOUPAGE DE L'ELEMENT :
C     -------------------------------------------------------
      CALL DECTRI(IELEM,MAT,N1,NDSDE,REFPO,REFAR,REFFA,NCGEL,ELEM,
     +            XYZG,NDIMES,NE)
C
      IEL = IELEM
      END
