      SUBROUTINE PROFM1(NTDL,MUA,MUB,MUC,LBDPDL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : FORMER MUC PROFIL MAXIMUM DES PROFILS MUA ET MUB
C  ---   ( MUC(I+1)-MUC(I) = MAX(MUA(I+1)-MUA(I),MUB(I+1)-MUB(I)) )
C        A PEUT ETRE DIAGONALE , B NE PEUT L'ETRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :A.PERRONNET LAN189 ET IRIA PARIS DECEMBRE 1978
C  .....................................................................
      DIMENSION MUA(*),MUB(*),MUC(*)
C
      MUC(1)=0
      LBDPDL=0
      IF(MUA(2).NE.1) GOTO 2
C
C     A DE PROFIL MUA N EST PAS DIAGONALE
C
      LA1=0
      LB1=0
      DO 1 I=1,NTDL
         LA2=MUA(I+1)
         LB2=MUB(I+1)
         L=MAX0(LA2-LA1,LB2-LB1)
         MUC(I+1)=MUC(I)+L
         LBDPDL=MAX0(LBDPDL,L)
         LA1=LA2
         LB1=LB2
    1 CONTINUE
      RETURN
C
C     A EST DIAGONALE
C
    2 L=NTDL+1
      DO 3 I= 2,L
         MUC(I)=MUB(I)
         LBDPDL=MAX0(LBDPDL,MUB(I)-MUB(I-1))
    3 CONTINUE
      END
