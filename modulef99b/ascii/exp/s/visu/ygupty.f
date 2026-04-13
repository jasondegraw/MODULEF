      subroutine ygupty(typstk,stack,rstack,dstack,ptstk)
      include 'td2d_params.ins'
      include 'genere.ins'
      integer typstk(mxstk)
      integer stack(mxstk),ptstk
      real rstack(mxstk)
      double precision dstack(mxstk)

      integer typ
      
      if(typstk(ptstk).eq.fdouble)then
        typstk(ptstk)=double
      elseif(typstk(ptstk).eq.freel)then
        typstk(ptstk)=reel
      elseif(typstk(ptstk).eq.fdynamique)then
        typstk(ptstk)=dynamique
      elseif(typstk(ptstk).eq.fentier)then
        typstk(ptstk)=entier  
      elseif(typstk(ptstk).eq.fbool)then
        typstk(ptstk)=entier  
      endif
      if(typstk(ptstk-1).eq.fdouble)then
        typstk(ptstk-1)=double
      elseif(typstk(ptstk-1).eq.freel)then
        typstk(ptstk-1)=reel
      elseif(typstk(ptstk-1).eq.fdynamique)then
        typstk(ptstk-1)=dynamique
      elseif(typstk(ptstk-1).eq.fentier)then
        typstk(ptstk-1)=entier  
      elseif(typstk(ptstk-1).eq.fbool)then
        typstk(ptstk-1)=entier  
      endif
      if(typstk(ptstk).eq.bool)then
        typstk(ptstk)=entier
      endif
      if(typstk(ptstk-1).eq.bool)then
        typstk(ptstk-1)=entier
      endif
      if(typstk(ptstk).eq.dynamique)then
        typstk(ptstk)=reel
      endif
      if(typstk(ptstk-1).eq.dynamique)then
        typstk(ptstk-1)=reel
      endif
      typ=max(typstk(ptstk),typstk(ptstk-1))
      if(typstk(ptstk).lt.typ)then
        if(typ.eq.double)then
          if(typstk(ptstk).eq.reel)then
            dstack(ptstk)=rstack(ptstk)
          else
            dstack(ptstk)=stack(ptstk)
          endif
        elseif(typ.eq.reel)then
          rstack(ptstk)=stack(ptstk)
        endif
      elseif(typstk(ptstk-1).lt.typ)then
        if(typ.eq.double)then
          if(typstk(ptstk-1).eq.reel)then
            dstack(ptstk-1)=rstack(ptstk-1)
          else
            dstack(ptstk-1)=stack(ptstk-1)
          endif
        elseif(typ.eq.reel)then
          rstack(ptstk-1)=stack(ptstk-1)
        endif
      endif
      typstk(ptstk)=typ
      typstk(ptstk-1)=typ
      end
      
