      SUBROUTINE DILNOP(M,NF1,NI1,NF2,NI2,A,B,C,XX,YY,ZZ,
     +                  LNNF,NNF,LNDSD,NNDSD)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P.DILNOP
C                       ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DILATATION D'UN MAILLAGE AUTOUR D'UN POINT FIXE QUELCONQUE
C -----
C
C PARAMETRES D'ENTREE :
C ---------------------
C   M           : SUPER TABLEAU M
C   NF1,NI1     : NUMERO ET NIVEAU DE LA S.D.E NOPO
C   NF2,NI2     : NUMERO ET NIVEAU DE LA S.D.S. NOPO
C   A,B,C       : FACTEURS DE DILATATION
C   XX,YY,ZZ    : COORDONNEES DU POINT FIXE
C   LNNF        : NBRE DE NUMEROS DE FRONTIERE A CHANGER
C   NNF(2*LNNF) : ANCIEN-NOUVEAU NUMERO DES FRONTIERES
C   LNDSD       : NBRE DE NUMEROS DE SOUS-DOMAINES A CHANGER
C   NNDSD(2*LNDSD) : ANCIEN-NOUVEAU NUMERO DES SOUS-DOMAINES
C ....................................................................
C   PROGRAMMEUR  : F.PISTRE     INRIA NOVEMBRE 1982
C ....................................................................
      DIMENSION M(*),NNF(*),NNDSD(*),ITYPE(1)
      DIMENSION TRANS(6)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
 1000 FORMAT (/,1X,'DILNOP APPELE MODNOP',/)
      IF (IMPRE.GT.0) WRITE (IMPRIM,1000)
C
C    DETERMINATION DE LA MATRICE DE TRANSFORMATION
C    ---------------------------------------------
      NTRANS   = 1
      TRANS(1) = A
      TRANS(2) = B
      TRANS(3) = C
      TRANS(4) = XX
      TRANS(5) = YY
      TRANS(6) = ZZ
      ITYPE(1) = 4
      INVER = 0
      CALL MODNOP(M,NF1,NI1,NF2,NI2,NTRANS,ITYPE,TRANS,
     +            INVER,LNNF,NNF,LNDSD,NNDSD)
      END
