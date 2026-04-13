        SUBROUTINE CP2M(BB,SIGME,NDC,NPO,KKK)
        DOUBLE PRECISION BB(*),SIGME(*)
C
        DO 20 K=1,NPO
          KK = K+NPO
          IND = 2*NPO*(NDC-1) + 2*(K-1)+1
          BB(K )= BB(K) + SIGME(IND)
          BB(KK) = BB(KK) + SIGME(IND+1)
20        CONTINUE
C
        RETURN 
        END

