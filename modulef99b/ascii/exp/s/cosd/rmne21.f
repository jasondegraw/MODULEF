      SUBROUTINE RMNE21(M,MILFOR,TAR,TARR,L1TAR,L2TAR,NDSDE,NPROV,NOPT,
     +                  X,NDIM,NPO,I1,IA,NBGROU,NAR,NBAR,NTYPE,LSUP,
     +                  FORCE,MILIEU)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  REMNEWR LES TABLEAUX DES CONSTANTES DU MATERIAU A PARTIR DES
C  ----   S.D  MILI ET FORCE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IADR  : ADRESSE DU TABLEAU CONCERNE
C     TAR   : TABLEAU A REMNEWR
C     LTAR  : NOMBRE DE MOTS DU TABLEAU TAR
C     NPROV : 1 SI S.D. MILI     -        2 SI S.D.FORC
C     NOPT  : TYPE DU MATERIAU  >0 ISOTROPE -   <0 ANISOTROPE
C     X     : COORDONNEES DES SOMMETS DE L ELEMENT COURANT
C     I1    : ADRESSE RELATIVE DANS TAR
C     IA    : ADRESSE DANS MAIL(CF S.D MAIL) DU DEBUT DE L ELEMENT
C     NTYPE : TYPE DE L'ELEMENT (2 SIMPLE, 5 DOUBLE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN  ** INRIA ** 1977
C                                   MODIFIE 1990
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  ...................................................................
      INTEGER TAR,TARR,L1TAR,L2TAR
      DIMENSION  M(*),NAR(LSUP,*),X(LSUP,NPO,*),TAR(*),TARR(*),
     +           NOPT(LSUP,*),MILFOR(7,*),XYZP(60) 
C
C ON EFFECTUE UNE BOUCLE SUR LES ARETES (OU LES FACES) LORSQUE L'ARETE 
C EST REFERENCEE, AVANT D'APPELER REMNEW, ON RECOPIE DANS LE TABLEAU 
C XYZP LES COORDONNEES DE L'ELEMENT COURANT
C  
      EXTERNAL FORCE,MILIEU
      IF ( (L1TAR+L2TAR) .EQ. 0) RETURN
      KK1=1
      KK2=1
      DO 1 K=1,NBAR
      DO 1 LV =1,LSUP
         IF (NAR(LV,K) .NE. 0)   THEN 
            CALL SCOPY(NPO*NDIM,X(LV,1,1),LSUP,XYZP,1)
            CALL RMNEW1(M,MILFOR,TAR(KK1),TARR(KK2),L1TAR,L2TAR,
     +                  NAR(LV,K),NPROV,NOPT(LV,K),XYZP,NDIM,NPO,
     +                  I1,K,IA,NBGROU,NTYPE,1,FORCE,MILIEU)
         ENDIF
         KK1=KK1+L1TAR/2
         KK2=KK2+L2TAR/2
    1 CONTINUE
      END
