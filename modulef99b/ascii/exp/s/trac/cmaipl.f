      SUBROUTINE CMAIPL( IFAU , CNOD , CSEF , IARE , APPL ,
     +                   M , AREP , BREP , PTM , NE2D , NSOM2D )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :     CREATION D'UN MAILLAGE 2D PAR COUPE D'UN MAILLAGE 3D PAR
C ---        UN PLAN
C ......................................................................
C PROGRAMMEUR : MEDIONI JEAN-LUC RNUR (DSCIT) 6 DECEMBRE 1985
C ......................................................................
C LES PARAMETRES :
C ---------------
C ENTREE
C  M      : SUPER-TABLEAU DE STOCKAGE DES SD
C  AREP   : MATRICE DE CHANGEMENT DE REPERE (ESPACE 3D AU 'REPERE PLAN')
C  BREP   : CHANGEMENT D'ORIGINE  (ESPACE 3D AU 'REPERE PLAN')
C  PTM    : PLAN D'EQUATION  PTM(1)*X+PTM(2)*Y+PTM(3)*Z+PTM(4)=0.
C           DROITE (CAS 2D) D'EQUATION  PTM(1)*X+PTM(2)*Y+PTM(4)=0.
C SORTIE
C  IFAU   : TABLEAU ASSOCIANT UN EF 3D A SA TRACE DANS LE PLAN (ADRESSE
C           DANS LE TABLEAU NOP5 )
C  CNOD   : COORDONNEES DES SOMMETS DU MAILLAGE 2D
C  CSEF   : DESCRIPTION DES E.F. (MEME FORMAT QUE NOP5)
C  IARE   : TABLEAU LIANT LES NOEUDS 2D AUX SOMMETS D'UNE ARETE 3D
C  APPL   : TABLEAU DES MESURES ALGEBRIQUES A CHAQUE NOEUD
C  NE2D   : NOMBRE D'ELEMENTS DU MAILLAGE 2D
C  NSOM2D : NOMBRE DE SOMMETS DU MAILLAGE 2D
C ....................................................................
C COMMON DE LA STRUCTURE DE DONNEES NOPO
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      DIMENSION APPL(*),CNOD(2,*)
      INTEGER   CSEF(*),IFAU(*),IARE(2,*)
C
      DIMENSION M(*)
C
      DIMENSION PTM( 4 )
      DIMENSION AREP(3,3),BREP(3)
C      DESCRIPTIONS DE L'EF TETRAEDRE 
C          ARETE-SOMMETS, ARETE-FACES ET NOEUD-FACES
      DIMENSION IAT5(2,6),IFAC5(2,6),NOFAC5(3,4)
C      DESCRIPTIONS DE L'EF PENTAEDRE 
      DIMENSION IAT6(2,9),IFAC6(2,9),NOFAC6(3,6)
C      DESCRIPTIONS DE L'EF HEXAEDRE 
      DIMENSION IAT7(2,12),IFAC7(2,12),NOFAC7(3,8)
C NUMERO ARETE      --1--   --2--   --3--   --4--   --5--   --6--
      DATA  IAT6  / 1 , 2 , 2 , 3 , 3 , 1 , 1 , 4 , 2 , 5 , 3 , 6 ,
C NUMERO ARETE      --7--   --8--   --9--
     +              4 , 5 , 5 , 6 , 6 , 4 /
C NUMERO ARETE      --1--   --2--   --3--   --4--   --5--   --6--
      DATA  IFAC6 / 1 , 3 , 1 , 5 , 1 , 2 , 2 , 3 , 3 , 5 , 2 , 5 ,
C NUMERO ARETE      --7--   --8--   --9--
     +              3 , 4 , 4 , 5 , 2 , 4 /
C NUMERO NOEUD      ----1----   ----2----   ----3----   ----4----
      DATA NOFAC6 / 1 , 2 , 3 , 1 , 3 , 5 , 1 , 2 , 5 , 2 , 3 , 4 ,
C NUMERO NOEUD      ----5----  -----6----
     +              3 , 4 , 5 , 2 , 4 , 5 /
C NUMERO ARETE     --1--   --2--   --3--   --4--   --5--   --6--
      DATA  IAT7  /1 , 2 , 2 , 3 , 3 , 4 , 4 , 1 , 1 , 5 , 2 , 6 ,
C NUMERO ARETE     --7--   --8--   --9--   --10--  --11--  --12--
     +             3 , 7 , 4 , 8 , 5 , 6 , 6 , 7 , 7 , 8 , 8 , 5 /
C NUMERO ARETE      --1--   --2--   --3--   --4--   --5--   --6--
      DATA  IFAC7 / 1 , 3 , 1 , 5 , 1 , 6 , 1 , 2 , 2 , 3 , 3 , 5 ,
C NUMERO ARETE      --7--   --8--   --9--   --10--  --11--  --12--
     +              5 , 6 , 2 , 6 , 3 , 4 , 4 , 5 , 4 , 6 , 2 , 4 /
C NUMERO NOEUD      ----1----   ----2----   ----3----   ----4----
      DATA NOFAC7 / 1 , 2 , 3 , 1 , 3 , 5 , 1 , 5 , 6 , 1 , 2 , 6 ,
C NUMERO NOEUD      ----5----   ----6----   ----7----   ----8----
     +              2 , 3 , 4 , 3 , 4 , 5 , 4 , 5 , 6 , 2 , 4 , 6 /
C NUMERO ARETE     --1--   --2--   --3--   --4--   --5--   --6--
      DATA  IAT5  /1 , 2 , 2 , 3 , 3 , 1 , 1 , 4 , 2 , 4 , 3 , 4/
C NUMERO ARETE     --1--   --2--   --3--   --4--   --5--   --6--
      DATA  IFAC5 /3 , 1 , 4 , 1 , 2 , 1 , 3 , 2 , 4 , 3 , 4 , 2/
C NUMERO NOEUD      ----1----   ----2----   ----3----   ----4----
      DATA NOFAC5 / 1 , 2 , 3 , 1 , 3 , 4 , 1 , 2 , 4 , 2 , 3 , 4 / 
C
C  1- INITIALISATION
C      1-1 INITIALISATION RELATIVE AU MAILLAGE 3D
      NCOPNP = M(IANOP2 + 3)
      NE     = M(IANOP2 + 4)
      NTYP   = M(IANOP2 + 22)
C      1-2 INITIALISATION RELATIVE AU MAILLAGE 2D
      NE2D   = 0
      IA2D   = 0
      NSOM2D = 0
C  2- RECHERCHE DE LA TRACE DES EF SUR LE PLAN
      IA= IANOP5 - 1 
      DO 1 I=1,NE
         NCGE  = M( IA + 1 ) 
         NAREF = NBARET(NCGE)
         IF ( NCGE .EQ. 5 ) THEN
            CALL CEFPLN ( IA , M , NCOPNP , NE2D , IA2D ,NSOM2D , NTYP ,
     +            APPL ,  AREP , BREP ,PTM , NAREF, IAT5, IFAC5, NOFAC5
     +           , CSEF , CNOD , IARE , IFAU )
         ELSE IF ( NCGE .EQ. 6 ) THEN
            CALL CEFPLN ( IA , M , NCOPNP , NE2D , IA2D ,NSOM2D , NTYP ,
     +            APPL,   AREP , BREP ,PTM , NAREF, IAT6, IFAC6, NOFAC6
     +           , CSEF , CNOD , IARE , IFAU )
         ELSE IF ( NCGE .EQ. 7 ) THEN
            CALL CEFPLN ( IA , M , NCOPNP , NE2D , IA2D ,NSOM2D , NTYP ,
     +            APPL,   AREP , BREP ,PTM , NAREF, IAT7, IFAC7, NOFAC7
     +           , CSEF , CNOD , IARE , IFAU )
         ELSE
C               CAS D'UN ELEMENT INCONNU
         END IF
    1 CONTINUE
      END
