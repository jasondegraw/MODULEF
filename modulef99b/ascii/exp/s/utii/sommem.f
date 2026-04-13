      SUBROUTINE SOMMEM(IA,N,M,L)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULE LA SOMME L=M(IA)+M(IA+1)+...+M(IA+N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    4 FORMAT(' %% ERREUR SOMMEM : LE PARAMETRE N DU SP SOMMEM=',I12)
      L=M(IA)
      IF(N-1) 1,2,3
    1 WRITE (IMPRIM,4) N
      STOP
    3 N1=N-1
         DO 5 I=1,N1
         L=L+M(IA+I)
    5    CONTINUE
    2 RETURN
      END
