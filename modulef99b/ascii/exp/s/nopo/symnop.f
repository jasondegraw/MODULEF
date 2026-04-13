      SUBROUTINE SYMNOP(M,XM,NF1,NI1,NF2,NI2,A,B,C,D,
     +                  LNNF,NNF,LNDSD,NNDSD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P.SYMNOP
C                       ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : SYMETRIE TRIDIM PAR RAPPORT A UN PLAN D'UNE S.D. NOPO
C ----- SYMETRIE BIDIM PAR RAPPORT A UNE DROITE D'UNE S.D. NOPO
C
C PARAMETRES D'ENTREE :
C ---------------------
C   M           : SUPER TABLEAU M
C   NF1,NI1     : NUMERO ET NIVEAU DE LA S.D.E NOPO
C   NF2,NI2     : NUMERO ET NIVEAU DE LA S.D.S. NOPO
C   A,B,C,D     : EQUATION DU PLAN ( SI 3-D )
C   A,B,C       : EQUATION DE LA DROITE (SI 2-D )
C   LNNF        : NBRE DE NUMEROS DE FRONTIERE A CHANGER
C   NNF(2*LNNF) : ANCIEN-NOUVEAU NUMERO DES FRONTIERES
C   LNDSD       : NBRE DE NUMEROS DE SOUS-DOMAINES A CHANGER
C   NNDSD(2*LNDSD) : ANCIEN-NOUVEAU NUMERO DES SOUS-DOMAINES
C ...................................................................
C   PROGRAMMEUR  : F.PISTRE     INRIA NOVEMBRE 1982
C ....................................................................
      DIMENSION M(*),XM(*),NNF(*),NNDSD(*),ITYPE(1)
      DIMENSION TRANS(4)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
 1000 FORMAT (/,1X,'SYMNOP APPELE MODNOP',/)
      IF (IMPRE.GT.0) WRITE (IMPRIM,1000)
C
C    DETERMINATION DE LA MATRICE DE TRANSFORMATION
C    ---------------------------------------------
      NTRANS   = 1
      TRANS(1) = A
      TRANS(2) = B
      TRANS(3) = C
      TRANS(4) = D
      ITYPE(1) = 2
      INVER    = 1
      CALL MODNOP(M,NF1,NI1,NF2,NI2,NTRANS,ITYPE,TRANS,
     +            INVER,LNNF,NNF,LNDSD,NNDSD)
      END
