      integer function find_obj(nomobj,typeob,typag,dim)
      character*(*) nomobj
      character*4 typeob
      integer dim,typag
c     recherche si l'objet nomobj de type typeob est deja present
c     si oui renvoie son adresse
       include 'td2d.ins'
c ======================================================================
      integer pto
       
c      print*,'FIND_OBJ: nomobj="',nomobj,'"'
c      print*,'FIND_OBJ: typob="',typeob,'"'
c      print*,'FIND_OBJ: typag=',typag
c      print*,'FIND_OBJ: dim=',dim
      find_obj=0
      do pto=1,nbobj    ! verifie qu'il n'y est pas deja 
c        print*,'    pto=',pto,' lnamobj=',lnamobj(pto)
        if(lnamobj(pto).gt.0)then
c          print*,'    namobj="',namobj(pto)(1:lnamobj(pto)),'"'
c          print*,'    typobj=',typobj(pto)
c          print*,'    typage=',typage(pto)
c          print*,'    dimobj=',dimobj(pto)
          if(namobj(pto)(1:lnamobj(pto)).eq.nomobj(1:len(nomobj))
     +    .and.typobj(pto).eq.typeob
     +    .and.typage(pto).eq.typag
     +    .and.( dimobj(pto).eq.dim 
     +       .or.typage(pto).eq.solu_elm.or.typage(pto).eq.solu_som)
     +    )then
            find_obj=pto
            return
          endif
        endif
      enddo
      end
