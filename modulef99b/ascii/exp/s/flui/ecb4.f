      SUBROUTINE ECB4 (M,NFB)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C     BUT : ECRIRE SUR LE FICHIER D'ACCES DIRECT NFB LE TAB. B4
C     -----
C           Y. DEPEURSINGE , EPFL , AVRIL 80 .
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*)
      COMMON /ALB/ N1(8),IAB2,N2(2),IAB3,N3(2),IAB4,LB4
      IF (NFB.EQ.0)  RETURN
      CALL OUVDIR (-NFB,NBPAGE,LPAGE,IPLEC,0,M)
      IALOPT = 0
      CALL READRE(1,':LOP',IALOPT,LPAGE,M,ICODE)
      NBLOC=M(IAB2+5)
      IPAGE=IPLEC-NBLOC
      LGTAB=0
      IA=IAB4
      DO 1 I=1,NBLOC
         IA=IA+LGTAB
         LGTAB=M(IAB3+I)-M(IAB3+I-1)
         IPAGE=IPAGE+1
         CALL ECPDIR (-NFB,IPAGE,M(IA),LGTAB,LPAGE,M(IALOPT))
    1 CONTINUE
      CALL TUER(':LOP',M)
      RETURN
      END
