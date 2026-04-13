      SUBROUTINE ACCA1R(MU,NONOEU,AA,AAA,LOA,
     +NFTAE,NOTMAE,NETAE,NE,NOE1,NTDL,NCODST,NTACE,A)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         S.P. ACCA1R
C                         -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CE SOUS PROGRAMME ASSEMBLE EN MEMOIRE CENTRALE LA MATRICE PROFIL
C ---   DU SYSTEME A PARTIR DES MATRICES ELEMENTAIRES POUR UN SEUL DEGRE
C       DE LIBERTE (D.L) PAR NOEUD
C PARAMETRES D ENTREE :
C ---------------------
C MU(I+1)   : ADRESSE DANS A DU COEFFICIENT DIAGONAL
C             DU DERNIER D.L. DU NOEUD I
C NONOEU(I) : NO DU IEME NOEUD DE L'ELEMENT COURANT
C AA ET AAA : MATRICE ELEMENTAIRE
C LOA       : ORDRE DE LA MATRICE ELEMENTAIRE CARREE AAA NON SYMETRIQUE
C NOTMAE    : NO PARMI LES TABLEAUX ASSOCIES A CHAQUE ELEMENT DE
C             LA MATRICE ELEMENTAIRE  A ASSEMBLER
C NETAE     : NBRE D ENREGISTREMENTS A LIRE AVANT LA BOUCLE SUR
C             LES ELEMENTS DE LA S.D TAE
C NE        : NOMBRE D'ELEMENTS DU MAILLAGE
C NOE1      : (NOMBRE DE NOEUDS +1)
C NTDL      : ORDRE DE LA MATRICE A
C NCODST    : 1 MU PAR D.L , 2 MU PAR NOEUDS ,-1 MU PAR D.L MATRICE
C             NON SYMETRIQUE
C NTACE     : NBRE TOTAL DE TABLEAUX ASSOCIES A CHAQUE ELEMENT
C PARAMETRE DE SORTIE :
C -------------------
C A MATRICE PROFIL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS SEPTEMBRE 1977
C ......................................................................
      DIMENSION MU(*),AAA(LOA,*),NONOEU(*),AA(*),A(*)
C
C     SAUT DES NETAE PREMIERS ENREGISTREMENTS DE LA S.D TAE
C
       REWIND NFTAE
            DO 5 N=1,NETAE
            READ(NFTAE)
    5       CONTINUE
C
      IF(NCODST) 6,7,6
    7 N=NTDL
      GOTO 8
    6 N=MU(NTDL+1)
C
C INITIALISATION DE LA MATRICE A
C
    8    DO 32 I=1,N
         A(I)=0.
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
C SAUT DES TABLEAUX INUTILES
   41          DO 42 J=1,NOT1
               READ(NFTAE) LE
   42          CONTINUE
   40    JNUM=1
         IF(NCODST) 2,3,3
    3    READ(NFTAE) LE,LZ,(AA(I),I=1,LZ)
         IF(LE.EQ.2 .AND. LZ.EQ.1 .AND. AA(1).EQ.0.) JNUM=0
         GOTO 4
    2    READ(NFTAE) LE,LZ,LZ1,((AAA(I,J),I=1,LZ),J=1,LZ1)
         IF(LE.EQ.3 .AND. LZ.EQ.1 .AND. LZ1.EQ.1 .AND. AAA(1,1).EQ.0.)
     +   JNUM=0
    4    IF(NOT2) 50,50,51
   51          DO 52 J=1,NOT2
               READ(NFTAE)
   52          CONTINUE
C
   50    IF(JNUM.EQ.0) GOTO 1
C
         IF(NCODST) 66,68,67
C
C        ASSEMBLAGE DE A NON SYMETRIQUE . MU PAR D.L
C
   66          DO 70 J=1,NOEUD
               JNUM=NONOEU(J)
                    DO 71 I=1,NOEUD
                    INUM=NONOEU(I)
                    J01=NCMUNS(INUM,JNUM,MU)
                    A(J01)=A(J01)+AAA(I,J)
   71               CONTINUE
   70          CONTINUE
         GOTO 1
C
C        ASSEMBLAGE  MATRICE DIAGONALE
C
   68          DO 69 J=1,NOEUD
               JNUM=NONOEU(J)
               A(JNUM)=A(JNUM)+AA(J)
   69          CONTINUE
         GOTO 1
C
C        ASSEMBLAGE D UNE MATRICE ELEMENTAIRE DIAGONALE DANS MATRICE
C        SYMETRIQUE PROFIL.(C.L. EN RELATION LINEAIRE)
C
   81          DO 82 J=1,NOEUD
               JNUM=NONOEU(J)
               JNUM=MU(JNUM+1)
               A(JNUM)=A(JNUM)+AA(J)
   82          CONTINUE
               GOTO 1
C
C ASSEMBLAGE A SYMETRIQUE . MU PAR D.L
C
   67    IF(NCODST.EQ.4) GOTO 81
         IA=0
              DO 20 J=1,NOEUD
              JNUM=NONOEU(J)
                        DO 23 I=1,J
                        INUM=NONOEU(I)
                        IF(JNUM- INUM) 27,30,30
C TRAITEMENT DE LA PARTIE TRIANGULAIRE SUPERIEURE
C DE A EN TERMES DE D.L.
C COMPTE TENU DU STOCKAGE DE LA SEULE PARTIE TRIANGULAIRE
C SUPERIEURE DE LA MATRICE ELEMENTAIRE
C RECHERCHE DU COEFFICIENT ELEMENTAIRE APPROPRIE
   30                   K=INUM
                        L=JNUM
                        GOTO 28
   27                   K=JNUM
                        L=INUM
   28                   IA=IA+1
                        J01=MU(L+1)-L+K
                        A(J01)=A(J01)+AA(IA)
   23                   CONTINUE
   20         CONTINUE
    1    CONTINUE
C
      END
