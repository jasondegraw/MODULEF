      SUBROUTINE LINOPO (M,IA,NCOPNP,NCGE,NMAE,NDSDE,NNO,NONO,
     .                   NPO,NOPOI,INING,LIGREF)
C
C***********************************************************************
C     BUT : LECTURE DU TABLEAU NOP5 D'UNE S.D. NOPO.
C
C     ARGUMENTS D'ENTREE :
C     --------------------
C     M      : TABLEAU M,
C     IA     : ADRESSE IANOP5 DU DEBUT DU TABLEAU NOP5.
C     ARGUMENTS DE SORTIE :
C     ---------------------
C     IA     : VALEUR ACTUALISEE ( DEBUT DE L'ELEMENT SUIVANT ),
C     LIGREF : TABLEAU DES REFERENCES DES ARETES ET NOEUDS TEL QUE, POUR
C              UN ELEMENT REFERENCE :
C              LIGREF(1) : NUMERO DE L'ELEMENT,
C              LIGREF(2) A LIGREF(NMAE) : REFERENCES DES ARETES PUIS DES
C              NOEUDS (2*NNO) OU SEULEMENT DES NOEUDS (NNO).
C     POUR LE RESTE :
C     MEMES MNEMONIQUES QUE DANS LA BROCHURE < DESCRIPTION DES S.D. >.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C-----------------------------------------------------------------------
C
      INTEGER         M(*),NONO(*),NOPOI(*),LIGREF(*)
C
      NCGE   = M(IA)
      IA = IA+1
      NMAE   = M(IA)
      IA = IA+1
      NDSDE  = M(IA)
      IA = IA+1
      NNO    = M(IA)
      DO 1 I=1,NNO
      IA = IA+1
    1 NONO(I) = M(IA)
      NPO = 0
      IF (NCOPNP.NE.1)  THEN
         IA = IA+1
         NPO = M(IA)
         DO 2 I=1,NPO
         IA = IA+1
    2    NOPOI(I) = M(IA)
      END IF
      IA = IA+1
      INING = 0
      IF (NMAE.GT.0)  THEN
         INING  = M(IA)
         DO 3 I=2,NMAE
         IA = IA+1
    3    LIGREF(I) = M(IA)
         IA = IA+1
      END IF
C
      END
