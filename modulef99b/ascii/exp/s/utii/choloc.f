      SUBROUTINE CHOLOC(A,NL,N)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C UTILITAIRE:SP CHOLOC
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:
C ----
C FACTORISE LA MATRICE A,PLEINE,SYMETRIQUE,DEFINIE POSITIVE,PAR LA
C METHODE DE CHOLESKY <=> A=(L)*(TL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE:
C --------------------
C A:PARTIE INFERIEURE DE LA MATRICE A FACTORISER,STOCKEE SOUS LA FORME
C D UN TABLEAU,DE LONGUEUR NL,DE HAUT EN BAS,DE GAUCHE A DROITE
C N:DIMENSION DE LA MATRICE A
C NL=N*(N+1)/2
C PARAMETRE DE SORTIE:
C ------------------
C A:MATRICE TRIANGULAIRE INFERIEURE;A=L,STOCKEE SOUS LA FORME D UN
C TABLEAU DE LONGUEUR NL,DE HAUT EN BAS,DE GAUCHE A DROITE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,MARS 1980
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION A,S
      DIMENSION A(NL)
      A(1)=DSQRT(A(1))
      DO1 I=2,N
      I1=I-1
      N1=(I-1)*I/2
              DO2 J=1,I1
              N2=(J-1)*J/2
              S=0.D0
              J1=J-1
              IF(J1.EQ.0) GOTO3
                         DO4 K=1,J1
                         S=S+A(N1+K)*A(N2+K)
    4                    CONTINUE
    3         A(N1+J)=(A(N1+J)-S)/A(N2+J)
    2         CONTINUE
      S=0.D0
               DO5 K=1,I1
               S=S+A(N1+K)*A(N1+K)
    5          CONTINUE
      A(N1+I)=DSQRT(A(N1+I)-S)
    1 CONTINUE
      END
