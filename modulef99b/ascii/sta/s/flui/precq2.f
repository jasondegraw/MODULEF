      SUBROUTINE PRECQ2 (M,F,NPI,U,XNU,DT,P,NOA,NBNOA,NADJ,IPE,SMV)
C PROGRAMMEUR : HECHT INRIA
C             : CARDOT INRIA 1985
C ******************************************************
      DIMENSION M(*),F(31,NPI),U(2,*),P(3,*),NOA(NBNOA),IPE(*),NADJ(2,*)
      DIMENSION C(2,4),NR(8),NP(4),NO(9),SA(2,4),SF(2)
      DOUBLE PRECISION C,F,SA2(4),SF2,UL(2,9),XNU,DT
      REAL SMV(2,*)
      EQUIVALENCE (SA2(1),SA(1,1)),(SF2,SF(1))
      COMMON /ALNOPO/LENOPO,NOPO0,IANOP0,LNOPO0,NOPO1,IANOP1,LNOPO1
     +                     ,NOPO2,IANOP2,LNOPO2,NOPO3,IANOP3,LNOPO3
     +                     ,NOPO4,IANOP4,LNOPO4,NOPO5,IANOP5,LNOPO5
      COMMON /IMPRES/NFIMP,IMPRE
      NE =M(IANOP2+4)
      IRACIN=IABS(NADJ(1,NOA(NBNOA)))
      DO 10 I=1,NE
       DO 10 J=1,3
   10   P(J,I)=0.
      I5=IPE(IRACIN)
      CALL CLNOPD (M,M,I5,NCGE,NDSDE,NOO,NO,NPO,NP,C,NR)
      DO 15 I=1,9
       DO 15 J=1,2
   15   UL(J,I)=U(J,NO(I))
      CALL PRE2Q2(C,F,NPI,UL,XNU,DT,0,SF2,SA2,P(1,IRACIN),P(2,IRACIN)
     +            ,P(3,IRACIN),SMV(1,NO(9)),SMV)
      IES=IRACIN
      DO  100 JORD=1,NBNOA
       DO 20 J=1,4
        J4=J+4
        IAR=NO(J4)
        IF(-IES.NE.NADJ(1,IAR)) GOTO 20
        IE=NADJ(2,IAR)
        IF(IMPRE.GE.8) WRITE (NFIMP,1001) IAR,IE,J,JORD,SA(1,J)
 1001   FORMAT(' N ARC ',I5,' N ELE ',I5,' J ',I2,' JORD',I5,G12.5)
        P(1,IE)=SA(1,J)
        P(2,IE)=SA(2,J)
   20  CONTINUE
       IORD=NBNOA+1-JORD
       IARC=NOA(IORD)
       IEE=IABS(NADJ(1,IARC))
       IES=IABS(NADJ(2,IARC))
       SF(1)=P(1,IES)
       SF(2)=P(2,IES)
       I5=IPE(IES)
       CALL CLNOPD (M,M,I5,NCGE,NDSDE,NOO,NO,NPO,NP,C,NR)
       DO 25 I=1,9
        DO 25 J=1,2
   25    UL(J,I)=U(J,NO(I))
       DO 30 J=5,8
        IAE=J-4
        IF(IARC.EQ.NO(J)) GOTO 40
   30  CONTINUE
       PRINT *,'PB DANS PRESQ2 STOP'
       CALL ARRET(85)
       STOP
C ..................................................
   40  CONTINUE
      IF(IMPRE.GE.7) WRITE(NFIMP,4001) JORD,IEE,IES,IARC,IAE
     +                                ,(NO(I),I=5,8)
 4001 FORMAT(4(I5,1X),1X,I1,1X,4(I5,1X))
      CALL PRE2Q2(C,F,NPI,UL,XNU,DT,IAE,SF2,SA2,P(1,IES),P(2,IES)
     +            ,P(3,IES),SMV(1,NO(9)),SMV(1,NO(IAE+4)))
      IF(IMPRE.GT.5) WRITE(NFIMP,5000) IES,(P(I,IES),I=1,3)
 5000 FORMAT( ' IE ',I5,3(5X,G12.6))
  100 CONTINUE
      END
