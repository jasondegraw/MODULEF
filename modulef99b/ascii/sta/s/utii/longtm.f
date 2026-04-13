      SUBROUTINE LONGTM(M,IA,N,L)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LONGTM : CALCULER LA SOMME M(IA) + M(IA+1) + .... + M(IA+N-2)
C  ------   I.E. SOMMER LES VALEURS DU TABLEAU AVANT M(IA+N-1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE 1983
C  ...................................................................
      DIMENSION M(*)
      L = 0
      IF ( N .EQ. 1 ) RETURN
      DO 1 I=1,N-1
         L = L + M( IA + I - 1 )
    1 CONTINUE
      END
