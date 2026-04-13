      SUBROUTINE CSNTA6(NE,NTACE,NTYTA,NONOEU,NOTMAT,
     +                  NFTAE,NTAE7,RS,DS,NFTAES,RNS,DNS)
C **********************************************************************
C BUT : TRANSFORMER LES MATRICES NOTMAT DE LA SD TAE DE SYMETRIQUE
C ----- EN NON-SYMETRIQUE
C
C PARAMETRES D ENTREE :
C ---------------------
C NE     : NOMBRE D ELEMENTS DU MAILLAGE
C NTACE  : NOMBRE DE TABLEAUX ASSOCIES A CHAQUE ELEMENT
C NONOEU : NUMEROS DES NOEUDS DE L ELEMENT COURANT DU MAILLAGE
C NTYTA  : TYPE DE LA MATRICE A DISSYMETRISER
C NOTMAT : NUMERO DU TABLEAU ELEMENTAIRE A TRANSFORMER DE SYMETRIQUE A
C          NON SYMETRIQUE
C NFTAE  : NUMERO DU FICHIER DE LA SDE TAE
C NTAE7  : TABLEAU ELEMENTAIRE D'ENTREE = RS = DS
C RS     : TABLEAU ELEMENTAIRE REEL D'ENTREE
C DS     : TABLEAU ELEMENTAIRE DOUBLE PRECISION D'ENTREE
C NFTAES : NUMERO DU FICHIER DE LA SDS TAE
C RNS    : TABLEAU ELEMENTAIRE REEL DE SORTIE
C DNS    : TABLEAU ELEMENTAIRE DOUBLE PRECISION DE SORTIE
C           RS DS SYMETRIQUE  DEVIENNENT RNS DNS NON SYMETRIQUE
C ......................................................................
C PROGRAMMEUR : PERRONNET ALAIN  INRIA   JUILLET 1985
C ......................................................................
      DOUBLE PRECISION DS(*),DNS(*)
      REAL             RS(*),RNS(*)
      INTEGER          NONOEU(*),NTAE7(*)
C
C     BOUCLE SUR LES ELEMENTS DU MAILLAGE
C     ===================================
      DO 1000 NOELEM=1,NE
         READ(NFTAE) LE,NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
         WRITE(NFTAES) LE,NTYPE,NOEUD,(NONOEU(I),I=1,NOEUD)
C
C        BOUCLE SUR LES TABLEAUX ELEMENTAIRES DE L ELEMENT NOELEM
C        --------------------------------------------------------
         DO 100 I=1,NTACE
            IF( I .NE. NOTMAT ) THEN
C           LE TABLEAU N EST PAS CONCERNE PAR LA NON SYMETRIE
               READ(NFTAE) LE,(NTAE7(J),J=1,LE)
               WRITE(NFTAES)LE,(NTAE7(J),J=1,LE)
               GOTO 100
            ENDIF
C
C           LA MATRICE A TRANFORMER.LECTURE SELON SON TYPE
            IF( NTYTA .NE. 5 ) THEN
               READ(NFTAE) LE,L1,(RS(J),J=1,L1)
            ELSE
               READ(NFTAE) LE,(NTAE7(J),J=1,LE)
               L1=NTAE7(1)
            ENDIF
C           LE RANG DE CETTE MATRICE
            L1=(SQRT(1.+8.*L1)-1.)*0.5 + 0.1
C
C           LES AFFECTATIONS DE SYMETRIQUE EN NON SYMETRIQUE
            LS   = 0
            J1L1 = 0
            DO 20 J=1,L1
               K1L1 = 0
               DO 10 K=1,J
C                 ADRESSE DES COEFFICIENTS(J,K) DANS RNS OU DNS
                  LS   = LS + 1
                  LNS1 = J + K1L1
                  LNS2 = K + J1L1
                  IF( NTYTA .NE. 5 ) THEN
                     RNS( LNS1 ) = RS( LS )
                     RNS( LNS2 ) = RS( LS )
                  ELSE
                     DNS( LNS1 ) = DS( LS )
                     DNS( LNS2 ) = DS( LS )
                  ENDIF
                  K1L1 = K1L1 + L1
   10          CONTINUE
               J1L1 = J1L1 + L1
   20       CONTINUE
         IF(NTYTA .NE. 5) THEN
            LE=2+L1*L1
            WRITE(NFTAES) LE,L1,L1,(RNS(J),J=1,L1*L1)
         ELSE
            LE=2+2*L1*L1
            WRITE(NFTAES) LE,L1,L1,(DNS(J),J=1,L1*L1)
         ENDIF
  100    CONTINUE
 1000 CONTINUE
      END
