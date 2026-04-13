      SUBROUTINE INVCRO(A,B,NL,N)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C UTILITAIRE :SP INVCRO
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:
C ----
C INVERSE LA MATRICE A,APRES QUE CELLE CI A ETE FACTORISEE PAR LA
C METHODE DE CROUT (C EST A DIRE APRES PASSAGE DE CROLOC)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE:
C -------------------
C A:MATRICE TRIANGULAIRE INFERIEURE,STOCKEE SOUS LA FORME D UN TABLEAU
C DE HAUT EN BAS,DE GAUCHE A DROITE
C (A REPRESENTE LE PARAMETRE DE SORTIE DE CROLOC)
C N:DIMENSION DE LA MATRICE A
C NL=N*(N+1)/2
C PARAMETRE DE SORTIE:
C --------------------
C B:MATRICE INVERSE DE A,STOCKEE SOUS LA FORME D UN TABLEAU DE
C LONGUEUR NL,DE HAUT EN BAS,DE GAUCHE A DROITE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,MARS 1980
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION A,B,S
      DIMENSION A(NL),B(NL)
C CONSTRUCTION DE LA MATRICE UNITE
C +++++++++++++++++++++++++++++++++
      DO1 J=1,N
      IF(J.EQ.N) GOTO2
      J1=J+1
               DO3 I=J1,N
               N1=(I-1)*I/2
               B(N1+J)=0.D0
    3          CONTINUE
    2 N1=(J-1)*J/2
      B(N1+J)=1.
      IF(J.GT.1) GOTO4
      J1=2
      GOTO5
    4 J1=J
C DESCENTE DU SYSTEME
C ++++++++++++++++++++
    5          DO6 I=J1,N
               S=0.D0
               I1=I-1
               N2=(I-1)*I/2
               IF(I1.LT.J) GOTO7
                         DO8 K=J,I1
                         N3=(K-1)*K/2
                         S=S+A(N2+K)*B(N3+J)
    8                    CONTINUE
    7          B(N2+J)=B(N2+J)-S
    6          CONTINUE
               DO9 I=J,N
               N2=(I-1)*I/2
               B(N2+J)=B(N2+J)/A(N2+I)
    9          CONTINUE
    1 CONTINUE
C REMONTEE DU SYSTEME
C ++++++++++++++++++++
      DO10 J=1,N
      IF(J.EQ.N) GOTO10
      N1=N-1
                DO11 I=J,N1
                II=N-I+J-1
                I1=II+1
                S=0.D0
                           DO12 K=I1,N
      N2=(K-1)*K/2
                           S=S+A(N2+II)*B(N2+J)
   12                      CONTINUE
                N2=(II-1)*II/2
                B(N2+J)=B(N2+J)-S
   11           CONTINUE
   10 CONTINUE
      END
