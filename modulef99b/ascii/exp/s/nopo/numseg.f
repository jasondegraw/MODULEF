      SUBROUTINE NUMSEG(TABSUP,REFP,ARETE,IEL,N1,NUMERO,MAT,
     +                  XYZG,NCGEL,ELEM,NE,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER OU RETROUVER LES NUMEROS GLOBAUX ( SP DE COLIB2 1989 )
C     ---   POUR LE SEGMENT IEL
C     IN : TABSUP : LES ELEMENTS GROSSIERS
C     --   IEL    : NUMERO DE L'ELEMENT TRAITE
C          REFP   : REFERENCE DES POINTS GROSSIERS
C          ARETE  : TABLEAU DES ARETES DE IEL
C                   REFERENCE , DECOUPE , LISTE DES SOMMETS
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
      INTEGER TABSUP(11,*),REFP(*),ARETE(1,*)
      REAL    XYZG(3,*)
      INTEGER IS(2),REFPO(2),REFAR(1)
      INTEGER MAT(1:3,0:N1+1),ELEM(36,*),NCGEL(*)
C
      DO 1 L=1,3
         DO 1 I=0,N1+1
            MAT(L,I) = 0
    1 CONTINUE
C
      NEL = (N1+1)
      DO 2 J=1,NEL
         DO 2 I=1,36
            ELEM(I,NE+J) = 0
    2 CONTINUE
C
      IELEM = IEL
      IEL   = 1
      NCGE = TABSUP(1,IEL)
      IF ( NCGE .NE. 2 ) THEN
         PRINT *,' %% NUMSEG : ERREUR CAR CODE ',NCGE,' DIFFERENT DE 2'
      END IF
C     ----------------------------------------------------------------
C     ---  LE SEGMENT     --------------------------------------------
C     ----------------------------------------------------------------
C     DEFINITION DE MAT :   ( J ET K NON UTILISES DANS CE CAS )
C     -----------------  MAT(1,I,J,K) : NUMERO GLOBAL DU POINT
C                        MAT(2,I,J,K) : PROVENANCE :   1 : POINT ,
C                               2 : ARETE , 3 : FACE , 4 INTERNE
C                        MAT(3,I,J,K) : NUMERO DE L'ITEM DE PROVENANCE
C     ----------------------------------------------------------------
      DO 3 I=1,2
         IS(I) = TABSUP(3+I,IEL)
    3 CONTINUE
C     ---------   REMPLIR LA MATRICE MAT  --------
C
C     ---   LES 2 COINS :
C
      MAT(1,0   )    = IS(1)
      MAT(2,0   )    = 1
      MAT(3,0   )    = 1
      MAT(1,N1+1)    = IS(2)
      MAT(2,N1+1)    = 1
      MAT(3,N1+1)    = 2
C     ---   LES NUMEROS PHYSIQUES :
      NDSDE = TABSUP(3,IEL)
      DO 4 I=1,2
         REFPO(I) = REFP(IS(I))
    4 CONTINUE
      DO 5 I=1,1
         REFAR(I) = ARETE(I,1)
    5 CONTINUE
C
C     ---   L' ARETE :
C
      DO 11 I=1,N1
         MAT(1,I) = ARETE(1,2+I)
         MAT(2,I) = 2
         MAT(3,I) = 1
   11 CONTINUE
C     -------------------------------------------------------
C        DECOUPAGE DE L'ELEMENT :
C     -------------------------------------------------------
      CALL DECSEG(IELEM,MAT,N1,NDSDE,REFPO,REFAR,NCGEL,ELEM,
     +            XYZG,NE)
C
      IEL = IELEM
      END
