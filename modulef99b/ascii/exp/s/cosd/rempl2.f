      SUBROUTINE REMPL2(M,IADR,TAR,LTAR,NDSDE,NPROV,NOPT,X,NDIM,NPO,
     +                   I1,IA,NBGROU,NAR,NBAR,NTYPE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  REMPLIR LES TABLEAUX DES CONSTANTES DU MATERIAU A PARTIR DES
C  ----   S.D  MILI ET FORCE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IADR  : ADRESSE DU TABLEAU CONCERNE
C     TAR   : TABLEAU A REMPLIR
C     LTAR  : NOMBRE DE MOTS DU TABLEAU TAR
C     NPROV : 1 SI S.D. MILI     -        2 SI S.D.FORC
C     NOPT  : TYPE DU MATERIAU  >0 ISOTROPE -   <0 ANISOTROPE
C     X     : COORDONNEES DES SOMMETS DE L ELEMENT COURANT
C     I1    : ADRESSE RELATIVE DANS TAR
C     IA    : ADRESSE DANS MAIL(CF S.D MAIL) DU DEBUT DE L ELEMENT
C     NTYPE : TYPE DE L'ELEMENT (2 SIMPLE, 5 DOUBLE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN  ** INRIA ** 1977
C  ...................................................................
      INTEGER TAR
      DIMENSION  M(*),NAR(*),X(NPO,*),TAR(*),NOPT(*)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      IF(LTAR.EQ.0) RETURN
      KK=1
      DO 1 K=1,NBAR
         IF(NAR(K).EQ.0) GO TO 2
         CALL REMPLI(M,IADR,TAR(KK),LTAR,NAR(K),NPROV,
     +                 NOPT(K),X,NDIM,NPO,I1,K,IA,NBGROU,NTYPE)
    2    KK=KK+LTAR
    1 CONTINUE
      END
