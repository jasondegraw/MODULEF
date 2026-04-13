      SUBROUTINE EVIMPR(M,T,U,US,LU,IMPR,NCLRL,NFBA,NFBDCL,NDSM,
     +   NZBDCL)
C  .................................................................
C    SUBROUTINE EVIMPR
C  .................................................................
C    BUT :  IMPRIMER LES RESULTATS (TABLEAU U LONGUEUR LU ) AU TEMPS
C           T PAR PAS NIMP.SAUVEGARDER LES SOLUTIONS SUR LE FICHIER
C           AUXILIAIRE NFBA.LE TABLEAU US LONGUEUR LU EST NECESSAIRE.
C  ..................................................................
C   P.L. GEORGE  . INRIA    OCTOBRE 1980
C  .................................................................
      DIMENSION M(*),U(*),US(*)
      INTEGER NZBDCL(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(/' **  SOLUTION AU TEMPS : ',G14.6//5(I5,1X,G12.4))
C
      IF (NCLRL.GT.0) GO TO 1
      IF (NFBA.GT.0) WRITE (NFBA) (U(K),K=1,LU)
      IF (IMPR.EQ.3) WRITE (IMPRIM,100) T,(K,U(K),K=10,LU,10)
      IF (IMPR.GT.3) WRITE (IMPRIM,100) T,(K,U(K),K=1,LU)
      RETURN
    1 CONTINUE
      IF ((IMPR.LE.2).AND.(NFBA.EQ.0)) RETURN
      CALL CL2TBR(LU,1.00,U,0.00,U,US)
      CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,US,NZBDCL(2))
      IF (IMPR.EQ.3) WRITE (IMPRIM,100) T,(K,US(K),K=10,LU,10)
      IF (IMPR.GT.3) WRITE (IMPRIM,100) T,(K,US(K),K=1,LU)
      IF (NFBA.GT.0) WRITE (NFBA) (US(K),K=1,LU)
      END
