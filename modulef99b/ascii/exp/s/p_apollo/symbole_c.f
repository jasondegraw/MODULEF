      logical function symbole_c (ch1,nbc1,x,y,taille,epais)
      character*(*) ch1
      integer nbc1,epais
      real x,y
      integer*2 taille
      common /bensapollo_ecran/ size
      integer*2 size(2)
      include '/sys/ins/gpr.ins.ftn'
c
      integer*2 c(2),r1,r2
      integer fill,i,cmd(5),nbcmd,st
      real t,h
      logical lgq
 
c      print *,'symbole_centre:',x,y,'''',ch1(1:1),'''',taille,epais
c     +       ,len(ch1)
      nbcmd = 1
      cmd(2)=2
      t = max(abs(taille*0.5),1.)
      if(nbc1.eq.1) then
        if(ch1(1:1).eq.'.') then
          t = t * 0.2
          cmd(1) = 4
        elseif(ch1(1:1).eq.'+') then
          t = t * 0.5
          cmd(1) = 1
        elseif(ch1(1:1).eq.'*') then
          t = t * 0.5
          nbcmd = 2
          cmd(1) = 1
          cmd(2) = 2
        elseif(ch1(1:1).eq.'x') then
          t = t * 0.5
          cmd(1) = 2
        elseif(ch1(1:1).eq.'X') then
          cmd(1) = 2
        elseif(ch1(1:1).eq.'o') then
          t = t * 0.5
          cmd(1) = 3
        elseif(ch1(1:1).eq.'O') then
          cmd(1) = 3
        elseif(ch1(1:1).eq.'0') then
          cmd(1) = 4
        else
         symbole_c = .false.
         return
        endif
      else
       symbole_c = .false.
       return
      endif
      do  i=1,nbcmd
c         print*,'i=',i,' cmd(i)=',cmd(i)
        if(cmd(i).eq.1)then
c         +
          h = t
          lgq=gpr_$acquire_display(st)
          call thick_l(x-h,y  ,x+h,y  ,epais)
          call thick_l(x  ,y-h,x  ,y+h,epais)
          call gpr_$release_display(st)
        elseif(cmd(i).eq.2)then
c        x
          h = t*.707
          lgq=gpr_$acquire_display(st)
          call thick_l(x-h,y-h,x+h,y+h,epais)
          call thick_l(x+h,y-h,x-h,y+h,epais)
          call gpr_$release_display(st)
        elseif(cmd(i).eq.3)then
c         o
          c(1)=int2(max(-32766.,min(32766.,x)))
          c(2)=int2(max(-32766.,min(32766.,float(size(2))-y)))
          r1 = int2(t+epais/2.)
          r2 = int2(min(t-epais/2.,float(r1-1)))
          lgq=gpr_$acquire_display(st)
          call gpr_$inq_fill_value(fill,st)
          call gpr_$circle_filled (c,r1,st)
          call gpr_$set_fill_value(0,st)
          call gpr_$circle_filled (c,r2,st)
          call gpr_$set_fill_value(fill,st)
          call gpr_$release_display(st)
        elseif(cmd(i).eq.4)then
c         o filled
c          c(1)=int2(max(-32766.,min(32766.,x)))
c          c(2)=int2(max(-32766.,min(32766.,size(2)-y)))
          c(1)=int2(x)
          c(2)=int2(float(size(2))-y)
          r1 = int2(max(t,1.))
          lgq=gpr_$acquire_display(st)
          call gpr_$inq_fill_value(fill,st)
          call gpr_$circle_filled (c,r1,st)
          call gpr_$release_display(st)
        endif
      enddo
      symbole_c = .true.
      end
