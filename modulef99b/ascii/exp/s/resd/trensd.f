      SUBROUTINE TRENSD(A,B,MU,NTDL,ALPHA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        UTILITAIRE TRENSD
C        ---------- -----
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FORMATION DE A+ALPHA*B : VERSION DOUBLE PRECISION
C -----
C A EST TRIANGULAIRE ET B EST PROFIL ,MU PAR DL
C NTDL : NOMBRE TOTAL DE DL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C                 A.PERRONNET LAN189 ET IRIA PARIS JANVIER 1979
C ......................................................................
      DOUBLE PRECISION A,B
      DIMENSION A(*),B(*),MU(*)
C
      IF(MU(2) .NE. 1) GOTO 10
C
C     B NON DIAGONALE SYMETRIQUE
C
      NTDL1=NTDL+1
C      N1=MU(NTDL1)   OPTIM
      K=1
      K1=1
      DO 5 JD=1,NTDL
      IAU=MU(JD+1)-MU(JD)
      K=K+JD-IAU
             DO 6 NL=1,IAU
             A(K)=A(K)+ALPHA*B(K1)
             K1=K1+1
             K=K+1
    6        CONTINUE
    5 CONTINUE
      GOTO 20
C
C     B EST DIAGONALE
C
   10 K1=0
            DO 11 JD=1,NTDL
            K1=K1+JD
            A(K1)=A(K1)+ALPHA * B(JD)
   11       CONTINUE
C
   20 RETURN
      END
