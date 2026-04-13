      SUBROUTINE TOPOLM(NU,NUT,NUI,NTI,NTTI,N,NT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. MARROCCO
C  ...................................................................
      DIMENSION NU(3,*),NUT(*),NUI(*),NTI(*),NTTI(*)
      DO 105 I=1,N
         NTTI(I)=0
  105 NTI(I)=0
      DO 200 J=1,NT
         DO 200 K=1,3
         I=NU(K,J)
  200 NTI(I)=NTI(I)+1
      DO 100 I=2,N
  100 NTTI(I)=NTTI(I-1)+NTI(I-1)
      DO 101 I=1,N
  101 NTI(I)=0
      DO 102 J=1,NT
         DO 102 K=1,3
         I=NU(K,J)
         NTI(I)=NTI(I)+1
         I1=NTTI(I)+NTI(I)
         NUT(I1)=J
  102 NUI(I1)=K
      END
