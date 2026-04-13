      SUBROUTINE CLNOP5(NDIM,NCOPNP,NOP5,IA,NCGE,NDSDE,NNO,NONO,
     +                  NPO,NOPOI,NOP4,COORP,NOREF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : LIRE NOP5 ET NOP4  POUR LES METTRE EN CLAIR
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C      NDIM    : DIMENSION DE L'ESPACE
C      NCOPNP  : 1 NOEUDS ET POINTS COINCIDENT
C                0 SINON
C      NOP4,5  : TABLEAUX DE LA S.D NOPO
C  -------------------
C  PARAMETRES MODIFIES  :
C  ---------------------
C      IA      : ACTUALISE ( DEBUT DE L'ELEMENT SUIVANT )
C  PARAMETRES DE SORTIE :
C  ---------------------
C      NCGE    : CODE DE L'ELEMENT
C      NDSDE   : NUMERO DU SOUS-DOMAINE
C      NNO     : NOMBRE DE NOEUDS
C      NONO    : LISTE DES NOEUDS
C      NPO     : NOMBRE DE POINTS
C      NOPOI   : LISTE DES POINTS
C      COORP   : COORDONNEES DES POINTS
C      NOREF   : TABLEAU DES NUMEROS DE REFERENCE
C                3-D : FACES,ARETES,POINTS
C                2-D : ARETES,POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
CC PROGRAMMEUR :  MARINA VIDRASCU   INRIA 1989
C ....................................................................
      DIMENSION NOP5(*),NONO(*),NOPOI(*),COORP(NDIM,*),NOREF(*)
      REAL NOP4(NDIM,*)
      NCGE   = NOP5(IA)
      NMAE   = NOP5(IA+1)
      NDSDE  = NOP5(IA+2)
      NNO    = NOP5(IA+3)
      IA     = IA+3
      DO 1 I=1,NNO
         NONO(I) = NOP5(IA+I)
    1 CONTINUE
      IA = IA+NNO
      IF (NCOPNP .NE. 1) THEN
         IA = IA+1
         NPO    = NOP5(IA)
         DO 2 I=1,NPO
            NOPOI(I) = NOP5(IA+I)
    2    CONTINUE
         IA = IA + NPO
      ELSE
          NPO    = NNO
          DO 3 I=1,NPO
             NOPOI(I) = NONO(I)
    3     CONTINUE
      END IF
      DO 4 I=1,NPO
         NP = NOPOI(I)
         DO 4 J=1,NDIM
            COORP(J,I) = NOP4(J,NP)
    4 CONTINUE
      IA = IA+1
      KS = NBSOME(NCGE)
      KA = NBARET(NCGE)
      KF = NBFACE(NCGE)
C
      DO 8 I = 1,KS+KA+KF
         NOREF(I)= 0
 8    CONTINUE
      IF (NMAE .EQ .0) RETURN
      INING = NOP5(IA)
C
      IF( INING.EQ.1) THEN
         NB1 = 0
         NB2 = KS+KA+KF
      ELSE IF (INING .EQ. 2) THEN
         NB1 = KF
         NB2 = KS+KA
      ELSE
         NB1 = KF+KA
         NB2 = KS
      END IF
      DO  5 I = 1,NB1
         NOREF(I) = 0
 5    CONTINUE
      DO 6 I = 1,NB2
         NOREF(I+NB1)= NOP5(IA+I)
 6    CONTINUE
      IA = IA + NMAE
      END
 


