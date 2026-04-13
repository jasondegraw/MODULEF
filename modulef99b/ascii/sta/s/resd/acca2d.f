      SUBROUTINE ACCA2D(M,MU,NONOEU,NODL,MUU,NTAE6,AA,AAA,LOA,
     +NFTAE,NOTMAE,NETAE,NE,NTDL,NCODST,NTACE,A)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C -----
C CE SOUS PROGRAMME ASSEMBLE LA MATRICE PROFIL DU
C SYSTEME  A PARTIR DES MATRICES ELEMENTAIRES POUR PLUSIEURS
C DEGRES DE LIBERTE (D.L) PAR NOEUD
C VERSION REELLE DOUBLE PRECISION ET COMPLEXE
C
C PARAMETRES D ENTREE :
C ---------------------
C MU(I+1): ADRESSE DANS A DU COEFFICIENT DIAGONAL
C          DU DERNIER D.L. DU NOEUD I
C NONOEU : NO DES NOEUDS DE L'ELEMENT COURANT
C MUU    : TABLEAU AUXILIAIRE
C NTAE6  : MATRICE ELEMENTAIRE AVEC 1 OU 2 ENTIERS DEVANT
C          VOIR L APPEL DE CE SP DANS ASMAPC
C AA,AAA : MATRICE ELEMENTAIRE AVEC 1 OU 2 INDICES AAA(LOA,LOA)
C NFTAE  : NO DU FICHIER EN ACCES SEQUENTIEL DE LA S.D TAE
C NOTMAE : NO PARMI LES TABLEAUX ASSOCIES A CHAQUE ELEMENT DE
C          LA MATRICE ELEMENTAIRE  A ASSEMBLER
C NETAE  : NBRE D ENREGISTREMENTS A LIRE AVANT D ARRIVER A LA BOUCLE
C          SUR LERS ELEMENTS DE LA S.D TAE
C NE     : NOMBRE D'ELEMENTS DU MAILLAGE
C NTDL   : ORDRE DE LA MATRICE A
C NCODST : 1 MU PAR D.L , 2 MU PAR NOEUDS ,-1 MU PAR D.L MATRICE
C          NON SYMETRIQUE
C NTACE  : NBRE TOTAL DE TABLEAUX ASSOCIES A CHAQUE ELEMENT
C
C PARAMETRE DE SORTIE :
C -------------------
C A      : MATRICE PROFIL
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++0
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS SEPTEMBRE 1977
C ......................................................................
      DOUBLE PRECISION AAA,AA,A
      DIMENSION MU(*),NODL(*),AAA(LOA,*),NONOEU(*),AA(*),A(*),
     +          MUU(*),NTAE6(*),M(*)
C
C
C     SAUT DES NETAE PREMIERS ENREGISTREMENTS DE LA S.D TAE
C
      REWIND NFTAE
          DO 6 N=1,NETAE
          READ(NFTAE)
    6     CONTINUE
C
      IF(NCODST) 7,8,7
    7 N=MU(NTDL+1)
      GOTO 9
    8 N=NTDL
C
C INITIALISATION DE LA MATRICE A
C
    9    DO 32 I=1,N
         A(I)=0.D0
   32    CONTINUE
C
      NOT1=NOTMAE-1
      NOT2=NTACE-(NOT1+1)
C   NTYPE : NUMERO CODE  DE L ELEMENT ACTUEL
C   NOEUD : NOMBRE  DE  SES NOEUDS
C   NONOEU: NUMERO DES NOEUDS DE L'ELEMENT
         DO 1 N=1,NE
         READ(NFTAE) LE, NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
         IF(NOT1) 40,40,41
C        SAUT DES TABLEAUX INUTILES
   41          DO 42 J=1,NOT1
               READ(NFTAE)
   42          CONTINUE
C
   40    JNUM=1
         READ(NFTAE) LE,(NTAE6(I),I=1,LE)
         IF(NCODST) 2,3,3
    3    IF(LE.EQ.3 .AND. AA(1).EQ.0.D0) JNUM=0
         GOTO 4
    2    IF(LE.EQ.4 .AND. AAA(1,1).EQ.0.D0) JNUM=0
C
    4    IF(NOT2) 50,50,51
   51          DO 52 J=1,NOT2
               READ(NFTAE)
   52          CONTINUE
C
C
C        NODL CONTIENT LE NO DE CHAQUE D.L DE L ELEMENT
C
   50    IF(JNUM.EQ.0) GOTO 1
         NDLEL=0
              DO 10 J=1,NOEUD
              JNUM=NONOEU(J)
              JM6=NDL(JNUM)
              JL=NDL(JNUM+1)-JM6
                     DO 11 JJ=1,JL
                     NODL(NDLEL+JJ)=JM6+JJ
   11                CONTINUE
              NDLEL=NDLEL+JL
   10         CONTINUE
C
C        CHOIX DU TRAITEMENT D ASSEMBLAGE
C
         IF(NCODST) 12,14,13
C
C        A NON SYMETRIQUE MU PAR D.L
C        ---------------------------
C
   12         DO 15 J=1,NDLEL
              JNUM=NODL(J)
                  DO 16 I=1,NDLEL
                  INUM=NODL(I)
                  JA=NCMUNS(INUM,JNUM,MU)
                  A(JA)=A(JA)+AAA(I,J)
   16             CONTINUE
   15         CONTINUE
         GOTO 1
C
C        A DIAGONALE TRAITEMENT PAR D.L.
C        ------------------------------
   14        DO 21 J=1,NDLEL
             JNUM=NODL(J)
             A(JNUM)=A(JNUM)+AA(J)
   21        CONTINUE
         GOTO 1
C
C        A SYMETRIQUE PROFIL . AA DIAGONALE
C        -----------------------------------
   25        DO 26 J=1,NDLEL
             JNUM=NODL(J)
             JNUM=MU(JNUM+1)
             A(JNUM)=A(JNUM)+AA(J)
   26        CONTINUE
         GOTO 1
C
C        A SYMETRIQUE TRAITEMENT PAR D.L
C        --------------------------------
C
   13    IF(NCODST.EQ.4) GOTO 25
         IAA=0
              DO 35 J=1,NDLEL
              JNUM=NODL(J)
                  DO 36 I=1,J
                  INUM=NODL(I)
                  IAA=IAA+1
                  IF(JNUM-INUM) 37,37,38
   37             K=JNUM
                  L=INUM
                  GOTO 39
   38             K=INUM
                  L=JNUM
   39             JA=MU(L+1)-L+K
                  A(JA)=A(JA)+AA(IAA)
   36             CONTINUE
   35       CONTINUE
    1    CONTINUE
C
      END
