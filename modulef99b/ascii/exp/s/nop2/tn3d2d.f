      SUBROUTINE TN3D2D(M,NFNO3D,NINO3D,NFNO2D,NINO2D)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRANSFORME UNE S.D.E. NOPO 3D EN S.D.S. NOPO 2D
C  ---   ( Z = 0. )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M      : LE SUPER TABLEAU
C  NF(NI)NO3D : FICHIER ET NIVEAU DE LA S.D.E. NOPO EN 3D
C  NF(NI)NO2D : FICHIER ET NIVEAU DE LA S.D.S. NOPO EN 2D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  :  F.PISTRE  INRIA  FEVRIER 82
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),MCNOPO(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)
      COMMON /ALNOPO/ NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                JFILL(12)
      EQUIVALENCE (MCNOPO(1),NENOPO)
 1000 FORMAT (1X,78('&')/' MODULE TN3D2D : ',20A4/1X,78('&'))
C
C    IMPRESSION DU TITRE
C    -------------------
      IF (IMPRE.GT.0) WRITE (IMPRIM,1000) NTITRE
C
C    RESTAURATION DE LA S.D.E. NO3D
C    ------------------------------
      CALL SDREST(M,'NOPO',NFNO3D,NINO3D,MCNOPO,19,
     +            NNO3D,IANO3D)
C
C    RECOPIE DANS NO2D
C    -----------------
      IANO2D = 0
      CALL COPISD(M,'NOPO',6,NINO3D,NNO3D,IANO3D,NINO2D,NNO2D,IANO2D)
C
C    MODIFICATIONS DE NOP0 ET NOP2 DANS NO2D
C    ---------------------------------------
      M(M(IANO2D+2)+29) = NINO2D
      IANOP2            = M(IANO2D+8)
      M(IANOP2)         = 2
C
C    NP = NOMBRE DE POINTS DU MAILLAGE
C    ---------------------------------
      NP = M(IANOP2+21)
C
C    CHARGEMENT DU TABLEAU NOP4
C    --------------------------
      IANOP4 = M(IANO2D+14)
      I3D    = M(IANO3D+14)
      DO 1 I = 1,NP
      M(IANOP4 + 2*I - 2) = M(I3D + 3*I - 3)
      M(IANOP4 + 2*I - 1) = M(I3D + 3*I - 2)
    1 CONTINUE
C
C    LA LONGUEUR DU TABLEAU NOP4 (COORDONNEES) DANS NO2D
C    DOIT ETRE EGALE A 2*NP
C    ----------------------
      LNOP4        = M(IANO2D+15)
      LNOP4        = 2 * LNOP4 / 3
      M(IANO2D+15) = LNOP4
      M(IANO2D+14) = 0
      CALL READRE(1,CHAR4(M(IANO2D+13)),M(IANO2D+14),M(IANO2D+15),M,N)
C
C    SAUVEGARDE DE LA S.D.S. NO2D
C    ----------------------------
      CALL INICSD(M,'NOPO',NINO2D,MCNOPO,19,NNO2D,IANO2D)
      CALL SDSAUV(M,'NOPO',NFNO2D,NINO2D,MCNOPO,19,
     +            NNO2D,IANO2D,         NMENOP)
      END
