      subroutine emshtr (t,opt)
c--------------------------------------------------------------------
c     forcer t a un triangle
c--------------------------------------------------------------------
      include 'emc2_commons.ins'
      integer t,i,ie,j,opt
      if(t.gt.nbt.or.t.lt.0) return
      if(nsea(1,t).le.0) return
      if(apavue(t).ne.0) then
        i=apavue(t)+3
        j = nsea(i,t)
        if(j.gt.0) then
          ie = j / 8
          j = j - 8 *ie - 3
          if(apavue(ie).eq.j) then
            apavue(t)  = 0
            apavue(ie) = 0
            nbtria = nbtria + 1
            nbquad = nbquad - 1
          else
            print *,' appli3:trianguler pb coherence apavue 1 :',t,ie
          endif
        else
          print *,' appli3:trianguler pb coherence apavue 2',t,j
        endif
      endif
      if(opt.ne.0) call emshdw (cr,nsea,apavue,6,t,opt)
      end
