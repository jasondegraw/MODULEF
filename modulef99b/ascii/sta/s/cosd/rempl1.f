      SUBROUTINE REMPL1(M,IAD1,NEL,ETRE,NPROV,NN1,NOPT,TAR,LTAR,
     +   EXIS,X,NDIM,NPO,I1,IAN,NBGR,NAR,NBAR,NTYPE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  VERIFIER Q UN ELEMENT A DES CARACTERISTIQUES SPECIALES ET
C   ----   FIGURE  DANS LES TABLEAUX MIL7 A MILA  (FOR7 A FORA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   IAD1  : ADRESSE DU TABLEAU CONCERNE
C   NEL   : NUMERO DE L ELEMENT
C   ETRE  : TABLEAU QUI POINTE SUR LES TABLEAUX  MIL6-9 (FOR6-9)
C   NPROV : 1  SI  S.D. MILI   -   2  SI  S.D. FORC
C   NOPT  : EN RETOUR  - TYPE DU MATERIAU   >0  ISOTROPE
C                                           <0  ANISOTROPE
C   NN1   : INDICE DANS MILI(FORC) DE L'ELEMENT  QUI SE REFERE A IAD1
C   TAR   : TABLEAU A REMPLIR
C   LTAR  : DIMENSION DE TAR
C   EXIS  : TABLEAU MILI(FORC) - FONCTION DE NPROV
C   X     : COORDONNEES DES SOMMETS DE L ELEMENT COURANT
C   NTYPE : TYPE DE L'ELEMENT (2 SIMPLE, 5 DOUBLE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN  ** INRIA **   1977
C  ...................................................................
      INTEGER ETRE,EXIS
      DIMENSION M(*),NAR(*),X(NPO,*),TAR(*),ETRE(*),EXIS(*),NOPT(*)
      N1 = 7
      GO TO (1,2,1,2,1,2),NPROV
    1 CONTINUE
      NO1 = NN1-4
      GO TO 3
    2 CONTINUE
      NO1 = NN1
    3 CONTINUE
C ---    VERIFIER QUE LE TABLEAU EXISTE   ---
      IF( EXIS(NN1) .EQ. 0 ) RETURN
      IF( NEL .NE. M(IAD1+N1*(ETRE(NO1)-1)) ) RETURN
      N = ETRE(NO1)
      ETRE(NO1) = ETRE(NO1) + 1
C
    6 CONTINUE
      NBG = -EXIS(NN1)
C
C    REMISE A ZERO DES VALEURS DES MATERIAUX
C    ---------------------------------------
      NB = MAX0(1,NBAR)
      LT = NB*LTAR
      DO 5 IN=1,LT
         TAR(IN) = 0.
    5 CONTINUE
C  ---     NUMERO D OPTION   ---
   11 CONTINUE
      NUM = M(IAD1+N1*(N-1)+2)
      NUM1 = MAX0(1,NUM)
      CALL REMPLI(M,IAD1,TAR,LTAR,NEL,NPROV,NOPT(NUM1),X,
     +            NDIM,NPO,I1,NUM,IAN,NBG,NTYPE)
      IF (NEL .NE. M(IAD1+N1*N) ) GOTO 10
      N = N+1
      ETRE(NO1) = ETRE(NO1) + 1
      GOTO 11
   10 CONTINUE
C
C   EVENTUELLE MISE A JOUR DES NUMEROS DE REFERENCE
C
      DO 4 I=1,NBAR
        IF( NAR(I) .EQ. 0 ) NAR(I) = 1000
    4 CONTINUE
      END
