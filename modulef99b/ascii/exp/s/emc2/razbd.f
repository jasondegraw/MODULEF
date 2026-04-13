      subroutine razbd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c      raz de la bd
c
      integer i
      print*,'RAZBD fondbd=',fondbd,' mxbd=',mxbd
 
      do 1 i=fondbd,mxbd
c        nbnode(i)=2
c        raison(i)=1.
c        nuref(gauche,i) =0
c        nuref(droit,i) =0
c        nuref1(gauche,i) =0
c        nuref1(droit,i) =0
c        nuref2(gauche,i) =0
c        nuref2(droit,i) =0
c        adjabd(i)=nil
        adp1(i)=nil
        adp2(i)=nil
        fissur(i)=.false.
c        do 2 j=0,5
c          bd(j,i)=vide
c2       continue
        bd(0,i)=vide
1     continue
      ptbd=0
      finbd = 0
      finbd3 =0
      nbt=0
      nbs=0
      nba=0
      nbsd=0
      nbtria = 0
      nbquad = 0
c     init pour les listes
      comp=nil
      sdomn=nil
      link=nil
      call inilst
      end
