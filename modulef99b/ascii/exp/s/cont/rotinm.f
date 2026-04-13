      SUBROUTINE ROTINM (AMAT4,AMAT5,AMAT6,NNCV,TRIGOG,NBNZA)
C
C***********************************************************************
C     BUT : REALISATION DES CHANGEMENTS DE BASE LOCAUX DE (N,T) EN
C           (X,Y) POUR LES EQUATIONS DE CONTACT ET DE FROTTEMENT,
C           POUR UN SYSTEME A MATRICE MORSE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER          DEBZ,FINZ,AMAT4(NTDL+1),AMAT5(*),NBNZA(2,NBZC),
     .                 NNCV(2,NBNC),ZONE
      DOUBLE PRECISION AMAT6(*),A1,A2,A3,DC,DC2,DS,DSC,DS2,
     .                 TRIGOG(4,NBZC)
      COMMON /CTFPAR/  NTDL,CTFPA1(4),NBZC,CTFPA2,NBNC,CTFPA3(3),NBCL,
     .                 CTFPA4(3)
C
C - - DESCRIPTION INOD DES NOEUDS IMPLIQUES
C
      FINZ = 0
      DO 6 ZONE=1,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEBZ  = FINZ + 1
      FINZ  = FINZ + NBNDZ
      DS    = TRIGOG(2,ZONE)
      DC    = TRIGOG(3,ZONE)
      DSC   = TRIGOG(4,ZONE)
      DS2   = DS*DS
      DC2   = DC*DC
*
      DO 6 INOD=DEBZ,FINZ
      ND = NNCV(1,INOD)
*
*          DANS A, NUMEROS LIG1 ET LIG2 DES EQUATIONS CORRESPONDANT
*          AU NOEUD ND TRAITE
*
      LIG2 = 2*ND
      LIG1 = LIG2 - 1
*
*          ROTATIONS...
*          ROTATIONS APPLIQUEES AUX COLONNES LIG1 ET LIG2 DES LIGNES
*          JUSQU'A LIG1-1 (PRODUIT A*T)
*
      IDEBLI = MAX0 (LIG1-NBCL,1)
      IFINLI = LIG1 - 1
      DO 2 IEQ=IDEBLI,IFINLI
      IF (AMAT5(AMAT4(IEQ+1)-1).GE.LIG1)  THEN
         IDEBK = AMAT4(IEQ  ) + 1
         IFINK = AMAT4(IEQ+1) - 2
         DO 1 K=IDEBK,IFINK
         IF (AMAT5(K).EQ.LIG1)  THEN
            A1         = AMAT6(K  )
            A2         = AMAT6(K+1)
            AMAT6(K  ) =  A1*DC - A2*DS
            AMAT6(K+1) =  A1*DS + A2*DC
            GOTO 2
         END IF
    1    CONTINUE
      END IF
    2 CONTINUE
*
*          ROTATIONS APPLIQUEES AUX COLONNES LIG1 ET LIG2 DES LIGNES
*          LIG2+1 A NTDL (PRODUIT A*T)
*
      IDEBLI = LIG2+1
      IFINLI = MIN0 (LIG2+NBCL,NTDL)
      DO 4 IEQ=IDEBLI,IFINLI
      IF (AMAT5(AMAT4(IEQ)+1).LE.LIG1)  THEN
         IDEBK = AMAT4(IEQ  ) + 1
         IFINK = AMAT4(IEQ+1) - 2
         DO 3 K=IDEBK,IFINK
         IF (AMAT5(K).EQ.LIG1)  THEN
            A1       = AMAT6(K  )
            A2       = AMAT6(K+1)
            AMAT6(K  ) =  A1*DC - A2*DS
            AMAT6(K+1) =  A1*DS + A2*DC
            GOTO 4
         END IF
    3    CONTINUE
      END IF
    4 CONTINUE
*
*          ROTATIONS APPLIQUEES A TOUTES LES COLONNES SAUF LIG1 ET LIG2
*          DES LIGNES LIG1 ET LIG2 (PRODUIT (TRANSPOSE T)*(A*T))
*
      IDEBK1 = AMAT4(LIG1) + 1
      IFINK1 = AMAT4(LIG2) - 1
      NBCOEF = AMAT4(LIG1+1) - AMAT4(LIG1)
      DO 5 K1=IDEBK1,IFINK1
      K2     = K1 + NBCOEF
      IF (AMAT5(K1).NE.LIG2 .AND. AMAT5(K2).NE.LIG1)  THEN
         A1        = AMAT6(K1)
         A2        = AMAT6(K2)
         AMAT6(K1) =  A1*DC - A2*DS
         AMAT6(K2) =  A1*DS + A2*DC
      ELSE
         KOL1 = K1
         KOL2 = K2
      END IF
    5 CONTINUE
*
*          ROTATIONS APPLIQUEES AUX ELEMENTS DU BLOC DIAGONAL LIG1-LIG2
*
      IFINK1        =  IFINK1+1
      IFINK2        =  IFINK1 + NBCOEF
      A1            =  AMAT6(IFINK1)
      A2            =  AMAT6(IFINK2)
      A3            =  AMAT6(KOL1  )
      AMAT6(IFINK1) =  A1*DC2 + A2*DS2 - 2.D0*A3*DSC
      AMAT6(IFINK2) =  A1*DS2 + A2*DC2 + 2.D0*A3*DSC
      AMAT6(KOL1  ) =  A3*(DC2-DS2) + (A1-A2)*DSC
      AMAT6(KOL2  ) =  AMAT6(KOL1)
*
    6 CONTINUE
C
      END
