      SUBROUTINE DECODA(NFAS,NO,N256,II)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     UTILITAIRE DECODA
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT:DECODAGE DES NUMEROS DES FRONTIERES CONTENUES DANS NFAS(NO)
C ---- N256/1,256,256**2,256**3/
C      NFAS(NO)=-214748648+II(1)+II(2)*256+II(3)*N256(3)+II(4)*N256(4)
C **********************************************************************
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS JUIN 1974
C ......................................................................
      LOGICAL   POSI
      DIMENSION NFAS(*),II(*),N256(*)
C
      I1=NFAS(NO)
      IF(I1) 6,5,5
C     DECALAGE DU AU FAIT QUE II(4) EST > 128
    6 I1=I1+2147483647
      I1=I1+1
      IF(I1.EQ.0) GO TO 3
      POSI=.FALSE.
      GOTO 1
    5 POSI=.TRUE.
    1    DO 2 I3=1,3
         I5=N256(5-I3)
         I4=I1/I5
         I1=I1-I4*I5
         II(5-I3)=I4
    2    CONTINUE
      II(1)=I1
      IF(POSI) II(4)=II(4)+128
      RETURN
    3    DO 4 I3=1,4
         II(I3)=0
    4    CONTINUE
      END
