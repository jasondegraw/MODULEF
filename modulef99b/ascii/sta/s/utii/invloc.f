      SUBROUTINE INVLOC(A,B,NL,N,NTM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C UTILITAIRE :SP INVLOC
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:
C ----
C DOUBLE BUTS,SUIVANT LA VALEUR DE NTM
C NTM=1 =>INVERSE UNE MATRICE A APRES QUE CELLE CI A ETE FACTORISEE
C PAR LA METHODE DE CHOLESKY (C EST A DIRE APRES LE PASSAGE DE CHOLOC)
C NTM=2 =>INVERSE UNE MATRICE TRIANGULAIRE INFERIEURE A
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE:
C -------------------
C A:MATRICE TRIANGULAIRE INFERIEURE,STOCKEE SOUS LA FORME D UN TABLEAU
C DE HAUT EN BAS,DE GAUCHE A DROITE
C (SI NTM=1,A REPRESENTE LE PARAMETRE DE SORTIE DE CHOLOC)
C N:DIMENSION DE LA MATRICE A
C NL=N*(N+1)/2
C NTM:NTM=1=>INVERSE LA MATRICE A APRES PASSAGE DE CHOLOC
C     NTM=2=>INVERSE UNE MATRICE TRIANGULAIRE INFERIEURE QUELCONQUE
C PARAMETRE DE SORTIE:
C --------------------
C B:MATRICE INVERSE DE A,STOCKEE SOUS LA FORME D UN TABLEAU DE
C LONGUEUR NL,DE HAUT EN BAS,DE GAUCHE A DROITE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR:DUPUY J M,LAN189,PARIS,MARS 1980
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION A,B,S
      DIMENSION A(NL),B(NL)
C ONSTRUCTION DE LA MATRICE UNITE
C +++++++++++++++++++++++++++++++
      DO1 J=1,N
      IF(J.EQ.N) GOTO2
      J1=J+1
               DO3 I=J1,N
               N1=(I-1)*I/2+J
               B(N1)=0.D0
    3          CONTINUE
    2 N2=(J-1)*J/2+J
      B(N2)=1.D0
      IF(J.GT.1) GOTO4
      B(1)=B(1)/A(1)
      J1=2
      GOTO5
    4 J1=J
C DESCENTE DU SYSTEME
C ++++++++++++++++++++
    5          DO6 I=J1,N
               N1=(I-1)*I/2
               I1=I-1
               S=0.D0
               IF(I1.LT.J) GOTO7
                          DO8 K=J,I1
                          N2=(K-1)*K/2+J
                          S=S+A(N1+K)*B(N2)
    8                     CONTINUE
    7          B(N1+J)=(B(N1+J)-S)/A(N1+I)
    6          CONTINUE
    1 CONTINUE
C NTM=2 LE PROGRAMME INVERSE SEULEMENT UNE MATRICE TRIANGULAIRE
C INFERIEURE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IF(NTM.EQ.2) RETURN
C REMONTEE DU SYSTEME
C ++++++++++++++++++++
      DO9 J=1,N
      N2=(N-1)*N/2
      B(N2+J)=B(N2+J)/A(N2+N)
      I1=N-1
      IF(J.EQ.N) GOTO9
               DO10 I=J,I1
               S=0.D0
               II=N-I+J-1
               J1=II+1
                          DO11 K=J1,N
                          N1=(K-1)*K/2
                          S=S+A(N1+II)*B(N1+J)
   11                     CONTINUE
               N1=(II-1)*II/2
               B(N1+J)=(B(N1+J)-S)/A(N1+II)
   10          CONTINUE
    9 CONTINUE
      END
