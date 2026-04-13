      SUBROUTINE INV1CR(P,N,M,EPS,NENTRE,NRETOU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RESOLUTION DE T(L)*D*L=P AVEC L TRIANGULAIRE SUPERIEURE
C  ---   DE DIMENSION  N*N ET D  DIAGONALE  P  PORTE LES RESULTATS
C        ( L A  UNE DIAGONALE UNITE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     M      : ADRESSE  DE P
C     EPS    : SEUIL DE PRECISION
C     NENTRE=1 => LES CALCULS CONTINUENT
C     NENTRE=0 => RETOUR AU PROGRAMME APPELANT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C  ...................................................................
      DOUBLE  PRECISION A,B
      DIMENSION P(N,N)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   15 FORMAT(' ** RESULTATS A VERIFIER : LE COEFFICIENT DIAGONAL ',I8,
     +       ' ADRESSE ',I8,' EST INFERIEUR AU SEUIL DE PRECISION ')
      DO 1 I=1,N
         A=0.D0
         IF(I.EQ. 1) GOTO 5
         II= I-1
         DO 2  L=1,II
    2       A=A + P(L,I)*P(L,I)*P(L,L)
    5    B=P(I,I)-A
   11    IF(DABS(B)-EPS*ABS(P(I,I))) 13,13,14
   13    WRITE (IMPRIM,15) I,M
         NRETOU=1
         IF ( NENTRE .EQ. 0 ) RETURN
   14    P(I,I)=B
         IF(I.EQ. N) GOTO 1
         III= I+1
         DO 3  J=III,N
            A=0.D0
            IF(I.EQ. 1) GOTO 3
            DO 4  L=1,II
    4          A=A + P(L,I)*P(L,J)*P(L,L)
    3       P(I,J)=(P(I,J)-A)/P(I,I)
    1 CONTINUE
      END
