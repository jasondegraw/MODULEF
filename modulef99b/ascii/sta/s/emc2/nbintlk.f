      integer function nbintlk(lst)
c---    nb d'intervalle sur liste --
c--   si lst >0 => on vide la liste --
      integer lst,compt,pt1
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
      compt = 0
       pt1=abs(lst)
4500      continue
          if(pt1.ne.nil)then
            compt=compt+nbnode(abs(car(pt1)))-1
            pt1=cdr(pt1)
            goto 4500
          endif
      nbintlk = compt
      if(lst.gt.0)call freel(lst)
      end
