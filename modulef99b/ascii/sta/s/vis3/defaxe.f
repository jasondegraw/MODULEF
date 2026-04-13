      SUBROUTINE DEFAXE (THETA,PHI,IS,IZ,ISIG,IPOS,IAXE)
C ***********************************************************
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION IS(2,*),IAXE(*),IZ(*),ISIG(*),IPOS(*)
      PI=3.141592653D0
      TH=THETA
      PH=PHI
    1 IF(TH.GE.0) GOTO 10
      TH=TH+PI+PI
      GOTO 1
   10 IF(PH.LT.-PI*.5) GOTO 20
      IF(PH.GT.PI*.5)  GOTO 30
      GOTO 50
   20 TH=TH+PI
      PH=PH+PI
      GOTO 10
   30 TH=TH+PI
      PH=PH-PI
      GOTO 10
   50 IO=MOD(INT((2.*TH)/PI),4)
      I1=MOD(INT(2.*(TH+PI/4.)/PI),2)
C
      IOZ=2-I1
      IOSIG=-1+2*MOD(INT((TH+.75*PI)/PI),2)
C
      IF(PH.LE.0) GOTO 1000
C
C        VUE DE DESSUS
C
      J1=MOD(1+IO,4)+1
      J2=MOD(2+IO,4)+1
      J3=MOD(3+IO,4)+1
      J4=J3+4
      J5=IO+5
      J6=J1+4
      IA1=MOD(IO+1,2)+1
      IA2=3-IA1
C
  500 CONTINUE
C
      IS(1,1)=J1
      IS(2,1)=J2
      IAXE(1)=IA1
      IZ  (1)=3
      ISIG(1)=1
      IPOS(1)=-1
C
      IS(1,2)=J2
      IS(2,2)=J3
      IAXE(2)=IA2
      IZ  (2)=3
      ISIG(2)=1
      IPOS(2)=-1
C
      IS(1,3)=J1
      IS(2,3)=J6
      IAXE(3)=3
      IZ  (3)=IOZ
      ISIG(3)=IOSIG
      IPOS(3)=+1
C
      IS(1,4)=J3
      IS(2,4)=J4
      IAXE(4)=3
      IZ  (4)=IOZ
      ISIG(4)=IOSIG
      IPOS(4)=-1
C
      IS(1,5)=J5
      IS(2,5)=J4
      IAXE(5)=IA1
      IZ  (5)=3
      ISIG(5)=1
      IPOS(5)=1
C
      IS(1,6)=J6
      IS(2,6)=J5
      IAXE(6)=IA2
      IZ  (6)=3
      ISIG(6)=1
      IPOS(6)=1
C
      RETURN
 1000 CONTINUE
      J1=MOD(1+IO,4)+1
      J2=MOD(IO  ,4)+1
      J3=MOD(IO+3,4)+1
      J4=J3+4
      J5=MOD(IO+2,4)+5
      J6=J1+4
      IA1=MOD(IO,2)+1
      IA2=3-IA1
      GOTO 500
      END
