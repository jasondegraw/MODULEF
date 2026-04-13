      SUBROUTINE NOEUDS(LSUP,L6,NNO,NDLEL,NNOD,L,NDLI,NODL,NNOMAX,
     +                  NDT)
C-----------------------------------------------------------------------
C  BUT : CONSTRUCTION DU TABLEAU NODL CONTENANT LE NUMERO DE CHAQUE
C  ----          DEGRE DE LIBERTE DU BLOC
C  PARAMETRES:
C  ----------
C     LSUP     :NOMBRE D'ELEMENTS DANS LE GROUPE EN COURS
C     NNO      :NOMBRE DE NOEUDS D'UN ELEMENT DU BLOC
C     NTDL     :NOMBRE TOTAL DE DEGRES DE LIBERTE
C     NNOD(I,J):NUMERO DU JEME NOEUD DE L'ELEMENT I
C     L(J)     :NOMBRE DE DEGRES DE LIBERTE DU NOEUD J DE CHAQUE ELEMENT
C               (LE MEME POUR TOUS LES ELEMENTS DU BLOC)
C     NDLI(J)  :NOMBRE DE DEGRES DE LIBERTE DES NOEUDS 1 A J.I.E.
C               I.E.NDLI(NNO)=NDLEL.
C-----------------------------------------------------------------------
      DIMENSION NDLI(0:NNO),NNOD(LSUP,NNO),L(NNO),NODL(LSUP,NDLEL),
     +           NDT(NNOMAX)
            NDLI(0)=0
          DO 20 J=1,NNO
C                L(J)    = NDL(NNOD(1,J)+1)-NDL(NNOD(1,J))
                L(J) = NDT(J)
                NDLI(J) = NDLI(J-1)+L(J)
   20     CONTINUE
          DO 30 J=1,NNO
          DO 30 JJ=1,L(J)
          DO 30 I=1,LSUP
                NODL(I,NDLI(J-1)+JJ)=NDL(NNOD(I,J))+JJ
   30     CONTINUE
      END
