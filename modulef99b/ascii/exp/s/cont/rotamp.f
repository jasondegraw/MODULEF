      SUBROUTINE ROTAMP (MUA5,MUA4,LIMLIG,LIMCOL,NNCV,TRIGOG,NBNZA)
C
C***********************************************************************
C     BUT : REALISATION DES CHANGEMENTS DE BASE LOCAUX DE (X,Y) EN
C           (NORMALE,TANGENTE) POUR LES EQUATIONS DE CONTACT ET
C           DE FROTTEMENT, POUR LA MATRICE D'UN SYSTEME PROFIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER          DEB,FIN,LIMCOL(NTDL),LIMLIG(NTDL),MUA4(NTDL+1),
     .                 NBNZA(2,NBZC),NNCV(2,NBNC),ZONE
      DOUBLE PRECISION A1,A2,A3,DC,DC2,DS,DSC,DS2,MUA5(*),
     .                 TRIGOG(4,NBZC)
      COMMON /CTFPAR/  NTDL,CTFPA1(4),NBZC,CTFPA2,NBNC,CTFPA3(7)
C
C - - DESCRIPTION INOD DES NOEUDS IMPLIQUES
C
      FIN = 0
      DO 3 ZONE=1,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEB   = FIN+1
      FIN   = FIN+NBNDZ
      DS    = TRIGOG(2,ZONE)
      DC    = TRIGOG(3,ZONE)
      DSC   = TRIGOG(4,ZONE)
      DS2   = DS*DS
      DC2   = DC*DC
*
      DO 3 INOD=DEB,FIN
      ND = NNCV(1,INOD)
*
*          DANS A, NUMEROS LIG1 ET LIG2 DES EQUATIONS CORRESPONDANT
*          AU NOEUD ND TRAITE
*
      LIG2 = 2*ND
      LIG1 = LIG2-1
*
*          ROTATIONS...
*          ROTATIONS APPLIQUEES AUX COLONNES LIG1 ET LIG2 DES LIGNES
*          JUSQU'A LIG1-1 (PRODUIT A*T)
*
      KDI = MUA4(LIG2)
      KSI = MUA4(LIG1)+1
      KL1 = KSI-1
      KL2 = KDI
      NBEL = KDI-KL1-1
      DO 1 I=1,NBEL
      KL1       = KL1+1
      KL2       = KL2+1
      A1        = MUA5(KL1)
      A2        = MUA5(KL2)
      MUA5(KL1) =  A1*DC + A2*DS
    1 MUA5(KL2) = -A1*DS + A2*DC
*
*          ROTATIONS APPLIQUEES A TOUTES LES COLONNES SAUF LIG1 ET LIG2
*          DES LIGNES LIG1 ET LIG2 (PRODUIT (TRANSPOSE T)*(A*T))
*
      LIMITE = MIN0 (LIMCOL(LIG1),LIMCOL(LIG2))
      IDEC   = 0
      DO 2 JEQ=LIG2+1,LIMITE
      IDEC = IDEC+1
      IF (LIG1.GE.LIMLIG(JEQ))  THEN
         KL2       = MUA4(JEQ+1)-IDEC
         KL1       = KL2-1
         A1        = MUA5(KL1)
         A2        = MUA5(KL2)
         MUA5(KL1) =  A1*DC + A2*DS
         MUA5(KL2) = -A1*DS + A2*DC
      END IF
    2 CONTINUE
*
*          ROTATIONS APPLIQUEES AUX ELEMENTS DU BLOC DIAGONAL LIG1-LIG2
*
      KL1       = KDI
      KL2       = MUA4(LIG2+1)
      KL3       = KL2-1
      A1        = MUA5(KL1)
      A2        = MUA5(KL2)
      A3        = MUA5(KL3)
      MUA5(KL1) =  A1*DC2 + A2*DS2 + 2.D0*A3*DSC
      MUA5(KL2) =  A1*DS2 + A2*DC2 - 2.D0*A3*DSC
      MUA5(KL3) =  A3*(DC2-DS2) + (A2-A1)*DSC
*
    3 CONTINUE
C
      END
