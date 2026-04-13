      SUBROUTINE NUMQUA(TABSUP,REFP,ARETE,FACE,IEL,N1,N2,NUMERO,MAT,
     +                  XYZG,NCGEL,ELEM,NE,NDIMES,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER OU RETROUVER LES NUMEROS GLOBAUX ( SP DE COLIB2 1989 )
C     ---   POUR LE QUADRANGLE IEL
C     IN : TABSUP : LES ELEMENTS GROSSIERS
C     --   IEL    : NUMERO DE L'ELEMENT TRAITE
C          REFP   : REFERENCE DES POINTS GROSSIERS
C          ARETE  : TABLEAU DES ARETES DE IEL
C                   REFERENCE , DECOUPE , LISTE DES SOMMETS
C          FACE   : TABLEAU DES FACES DE IEL
C                   REFERENCE , LISTE DES SOMMETS
C          N1,N2  : PARAMETRES DE DECOUPE
C          NUMERO : PREMIER NUMERO DE POINT DISPONIBLE
C          NE     : NOMBRE D'ELEMENTS DEJA GENERES
C     OUT :
C     ---  ELEM(36,*) : DESCRIPTION DES ELEMENTS
C          NE         : NOMBRE D'ELEMENTS GENERES
C          NUMERO     : CF CI-DESSUS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER TABSUP(11,*),REFP(*),ARETE(4,*),FACE(1,*)
      REAL    XYZG(3,*)
      INTEGER IS(4),REFPO(4),REFAR(4),REFFA(1)
      INTEGER MAT(1:3,0:N1+1,0:N2+1),ELEM(36,*),NCGEL(*)
C
      DO 1 L=1,3
         DO 1 I=0,N1+1
            DO 1 J=0,N2+1
               MAT(L,I,J) = 0
    1 CONTINUE
C
      NEL = (N2+1)*(N1+1)
      DO 2 J=1,NEL
         DO 2 I=1,36
            ELEM(I,NE+J) = 0
    2 CONTINUE
C
      IELEM = IEL
      IEL   = 1
      NCGE = TABSUP(1,IEL)
      IF ( NCGE .NE. 4 ) THEN
         PRINT *,' %% NUMQUA : ERREUR CAR CODE ',NCGE,' DIFFERENT DE 4'
      END IF
C     ----------------------------------------------------------------
C     ---  LE QUADRANGLE  --------------------------------------------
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
      MAT(1,0,0)          = IS(1)
      MAT(2,0,0)          = 1
      MAT(3,0,0)          = 1
      MAT(1,N1+1,0)       = IS(2)
      MAT(2,N1+1,0)       = 1
      MAT(3,N1+1,0)       = 2
      MAT(1,N1+1,N2+1)    = IS(3)
      MAT(2,N1+1,N2+1)    = 1
      MAT(3,N1+1,N2+1)    = 3
      MAT(1,0,N2+1)       = IS(4)
      MAT(2,0,N2+1)       = 1
      MAT(3,0,N2+1)       = 4
C     ---   LES NUMEROS PHYSIQUES :
      NDSDE = TABSUP(3,IEL)
      DO 4 I=1,4
         REFPO(I) = REFP(IS(I))
    4 CONTINUE
      DO 5 I=1,4
         REFAR(I) = ARETE(I,1)
    5 CONTINUE
      DO 6 I=1,1
         REFFA(I) = FACE(I,1)
    6 CONTINUE
C
C     ---   LES 4 ARETES ( DANS LEUR ORDRE ) :
C
      DO 11 I=1,N1
         MAT(1,I,0) = ARETE(1,2+I)
         MAT(2,I,0) = 2
         MAT(3,I,0) = 1
   11 CONTINUE
C
      DO 12 J=1,N2
         MAT(1,N1+1,J) = ARETE(2,2+J)
         MAT(2,N1+1,J) = 2
         MAT(3,N1+1,J) = 2
   12 CONTINUE
C
      DO 13 J=1,N1
         I = N1+1-J
         MAT(1,J,N2+1) = ARETE(3,2+I)
         MAT(2,J,N2+1) = 2
         MAT(3,J,N2+1) = 3
   13 CONTINUE
C
      DO 14 K=1,N2
         I = N2+1-K
         MAT(1,0,K) = ARETE(4,2+I)
         MAT(2,0,K) = 2
         MAT(3,0,K) = 4
   14 CONTINUE
C
C      ---   LA FACE :
C
      NUM  = 2
      DO 21 J=1,N2
         DO 31 I=1,N1
            MAT(1,I,J) = FACE(1,NUM)
            MAT(2,I,J) = 3
            MAT(3,I,J) = 1
            NUM = NUM + 1
   31    CONTINUE
   21 CONTINUE
C     -------------------------------------------------------
C        DECOUPAGE DE L'ELEMENT :
C     -------------------------------------------------------
      CALL DECQUA(IELEM,MAT,N1,N2,NDSDE,REFPO,REFAR,REFFA,NCGEL,
     +            ELEM,XYZG,NDIMES,NE)
C
      IEL = IELEM
      END
