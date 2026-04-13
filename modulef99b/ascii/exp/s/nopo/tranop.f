      SUBROUTINE TRANOP(M,NF1,NI1,NF2,NI2,A,B,C,
     +                  LNNF,NNF,LNDSD,NNDSD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P.TRANOP
C                       ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : TRANSLATION D'UN MAILLAGE NOPO
C -----
C
C PARAMETRES D'ENTREE :
C ---------------------
C   M           : SUPER TABLEAU M
C   NF1,NI1     : NUMERO ET NIVEAU DE LA S.D.E NOPO
C   NF2,NI2     : NUMERO ET NIVEAU DE LA S.D.S. NOPO
C   A,B,C       : COORDONNEES DU VECTEUR TRANSLATION
C   LNNF        : NBRE DE NUMEROS DE FRONTIERE A CHANGER
C   NNF(2*LNNF) : ANCIEN-NOUVEAU NUMERO DES FRONTIERES
C   LNDSD       : NBRE DE NUMEROS DE SOUS-DOMAINES A CHANGER
C   NNDSD(2*LNDSD) : ANCIEN-NOUVEAU NUMERO DES SOUS-DOMAINES
C ...................................................................
C   PROGRAMMEUR  : F.PISTRE     INRIA NOVEMBRE 1982
C ....................................................................
      DIMENSION M(*),NNF(*),NNDSD(*)
      DIMENSION TRANS(3),ITYPE(1)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
 1000 FORMAT (/,1X,'TRANOP APPELE MODNOP',/)
      IF (IMPRE.GT.0) WRITE (IMPRIM,1000)
      NTRANS   = 1
      TRANS(1) = A
      TRANS(2) = B
      TRANS(3) = C
      ITYPE(1) = 1
      INVER = 0
      CALL MODNOP(M,NF1,NI1,NF2,NI2,NTRANS,ITYPE,TRANS,
     +            INVER,LNNF,NNF,LNDSD,NNDSD)
      END
