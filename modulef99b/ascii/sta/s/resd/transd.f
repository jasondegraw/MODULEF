      SUBROUTINE TRANSD(RA,NTDL,ICODE,MUA,A,MUB,B, C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      SP TRANSD
C                      ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : C= A + RA * B  A MATRICE PROFIL, B PROFIL OU DIAGONALE
C ----- C A LE MEME PROFIL QUE A
C       VERSION DOUBLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C RA     : SCALAIRE REEL DOUBLE PRECISION
C NTDL   : ORDRE DES MATRICES A B C
C ICODE  : 0 SI B EST DIAGONALE
C          1 SI A ET B ONT MEME PROFIL
C          2 SI LE PROFIL DE A CONTIENT CELUI DE B C-A-D
C            MUA(I+1)-MUA(I) >= MUB(I+1)-MUB(I) I=1,...NTDL
C MUA    : POINTEUR DES ADRESSES DES COEFFICIENTS DIAGONAUX DE A
C A      : MATRICE PROFIL
C MUB    : POINTEUR DES ADRESSES DES COEFFICIENTS DIAGONAUX DE B
C B      : MATRICE PROFIL(ICODE=1 OU 2) DIAGONALE(ICODE=0)
C
C PARAMETRE DE RESULTAT:
C --------------------
C C      : MATRICE PROFIL RESULTAT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS DECEMBRE 1978
C ......................................................................
      DOUBLE PRECISION RA,A,B,C
      DIMENSION MUA(*),A(*),MUB(*),B(*),C(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT('0',130('%')/' ERREUR TRANSD:LE PROFIL DE A NE CONTIENT PAS
     + CELUI DE B'/1X,130('%'))
C
      IF(ICODE-1) 1,4,5
C
C     B NEST PAS DIAGONALE . A ET B ONT MEME PROFIL
C
    4 N=MUA(NTDL+1)
            DO 2 I=1,N
            C(I)=A(I)+RA*B(I)
    2       CONTINUE
      RETURN
C
C     B EST DIAGONALE
C
    1       DO 3 I=1,NTDL
            N=MUA(I+1)
            C(N)=A(N)+RA*B(I)
    3       CONTINUE
      RETURN
C
C     LE PROFIL DE A CONTIENT CELUI DE B
C
    5 LA1=0
      LB1=0
            DO 6 I=1,NTDL
            LA2=MUA(I+1)
            L  =MUB(I+1)
            L=LA2-LA1 -L+LB1
            IF(L) 7,8,9
    9       L1=LA1+1
            L2=LA1+L
                 DO 10 N=L1,L2
                 C(N)=A(N)
   10            CONTINUE
C
    8       L1=LA1+L+1
                 DO 11 N=L1,LA2
                 LB1=LB1+1
                 C(N)=A(N)+RA*B(LB1)
   11            CONTINUE
            LA1=LA2
    6       CONTINUE
      RETURN
C
    7 WRITE (IMPRIM,100)
      STOP
      END
