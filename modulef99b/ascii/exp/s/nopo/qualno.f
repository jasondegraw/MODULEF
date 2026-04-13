      SUBROUTINE QUALNO(M,XM,NFNOPE,NINOPE,SEUIL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RIMPRIMER LA QUALITE DES ELEMENTS D'UN MAILLAGE 2D
C ---  
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  M          : SUPER-TABLEAU
C  NF(NI)NOPE : S.D.E. NOPO ET NIVEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  P.L. GEORGE INRIA 1992.
C ....................................................................
      DIMENSION M(*),XM(*)
      INTEGER   NZNOPO(19)
  100 FORMAT(/1X,78('&')/' MODULE QUALNO : '/1X,78('&')/)               #F
  101 FORMAT(/1X,78('&')/' FIN DU MODULE QUALNO  '/1X,78('&')/)         #F
  102 FORMAT(' %% ERREUR QUALNO : NOEUDS ET POINTS NE COINCIDENT PAS')  #F
C 100 FORMAT(/1X,78('&')/' MODULE QUALNO : '/1X,78('&')/)               #GB
C 101 FORMAT(/1X,78('&')/' END OF MODULE QUALNO  '/1X,78('&')/)         #GB
C 102 FORMAT(' %% ERROR QUALNO : NODES AND POINTS ARE DISTINCT')        #GB
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,100)
C
C     RESTITUTION DE LA S.D.E. NOPO
C     -----------------------------
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPO,ICNOPO)
C
C     TEST
C     ---   
      IANOP2 = M( ICNOPO + 8 )
      NCOPNP = M( IANOP2 + 3 )
      IF ( NCOPNP .NE. 1 ) THEN
         WRITE (IMPRIM,102)
         STOP
      END IF
C
C   CALCUL DE LA QUALITE
C   --------------------
      NP    = M( IANOP2 + 21 )
      NE    = M( IANOP2 +  4 )
      NDIM  = M( IANOP2      )
      IANOP4 = M( ICNOPO + 14 )
      IANOP5 = M( ICNOPO + 17 )
      CALL QUALN1(NDIM,SEUIL,NCOPNP,M(IANOP5),XM(IANOP4),NE,NP)
C
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,101)
      END
