       SUBROUTINE C2PM(BB,SIGME,NDC,NPO)
       DOUBLE PRECISION BB(*),SIGME(*)
       DO 10 K=1,NPO
          KK = K + NPO
          IND = 2*NPO*(NDC-1) + 2*(K-1) + 1 
          BB(K) = BB(K) + SIGME(IND)
          BB(KK) = BB(KK) + SIGME(IND+1)
10    CONTINUE
      RETURN 
      END
