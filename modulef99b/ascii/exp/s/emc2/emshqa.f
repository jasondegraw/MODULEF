      subroutine emshqa (are,t,opt,err)
c-----------------------------------------------------------------------
c   but : quadrangulariser un 2 triangles adjacent par l'arete are,t
c      si are est un arete
c      sinon les 3 triangles adjacents  a t et t (are = 0)
c-----------------------------------------------------------------------
      integer are,t,opt,err
      include 'emc2_commons.ins'
      integer i,ie
      logical emshcv
      external emshcv
      if(apavue(t).eq.0) then
        if(are.ge.4.and.are.le.6) then
          if(emshcv(cr,nsea,are,t,cosmnq,cosmxq)) then
            i=nsea(are,t)
            ie = i/8
            if(apavue(ie).eq.0) then
              i = i - 8*ie
              apavue(ie) = i - 3
              apavue(t)  = are-3
              nbtria = nbtria - 2
              nbquad = nbquad + 1
              if(opt.ge.50) call mshdwe (t)
              if(opt.ge.50) call mshdwe (ie)
            else
              call scrtch('on ne peut quadranguler que des triangles '
     +                  //'adjacent')
              err = 3
            endif
          else
            if(nsea(are,t).lt.0) then
              err = 4
              call scrtch('on ne quadrangule pas (arete frontiere)')
            else
              err = 5
              call scrtch('on ne quadrangule pas (limites angulaires)')
            endif
          endif
        else
c          on ajoute un point au milieux du triangle
          if(cosmxq.gt.-.5) then
            call scrtch('on ne peut quadrangulariser ces 4 triangles'
     +                //' (1 angle = 120 degres)')
            err = 2
            return
          endif
          nbs = nbs + 1
          if(nbs.ge.nbpmx) then
            call scrtch('appli3.emshqa:trop de sommets generes')
            err = 2
            return
          endif
        
          cr(1,nbs)=(cr(1,nsea(1,t))+cr(1,nsea(2,t))+cr(1,nsea(3,t)))/3.
          cr(2,nbs)=(cr(2,nsea(1,t))+cr(2,nsea(2,t))+cr(2,nsea(3,t)))/3.
          refs(nbs)=0
          abcurv(nbs) = 0.
          nsorig(nbs)=nbs
c         print *,' add point x,y',x,y,' t ',t,nbs,freetr,nbt
          apavue(t)=4
          call emshap (t,nbs,cr,nsea,reft,apavue,areadj,freetr
     +               ,nbt,nbs,cosmnq,cosmxq,opt,err)
          if(err.eq.-1) then
            nbs = nbs -1
            call scrtch('on ne peut quadrangulariser ces 4 triangles')
            apavue(t)=0
          elseif(err.eq.-2) then
            nbs = nbs -1
            call scrtch('on ne peut quadrangulariser ces 4 triangles'
     +                //' (pb angle)')
            apavue(t)=0
          else
            nbtria = nbtria - 4
            nbquad = nbquad + 3
          endif
        endif
      else
        call scrtch('on ne peut quadranguler que des triangles origine')
        err = 1
      endif
      end
