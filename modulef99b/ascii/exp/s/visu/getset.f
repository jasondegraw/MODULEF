       subroutine getset(ordre,dimc,stypcle,typcle,nam,lnam,tab,nb
     + ,pto,typag)
       character*(*) ordre
       character*1 dimc
       character*4 stypcle,typcle
       character*(*) nam
       integer lnam,pto,typag
       real  tab(*)
       integer nb
      external get_obj
      integer  get_obj
      include 'td2d.ins'
      include 'bds.ins'
c ======================================================================
           
       integer i,j,k,l,dim

c       print*,ordre,': dimc= ',dimc,' stypcle= ',stypcle
c     +       ,' typcle= ',typcle,' nam="',nam(1:lnam),'"'   
c     +       ,' typag=',typag,' pto=',pto,' nb=',nb
      if(dimc.eq.'2')then
        dim=2
      else
        dim=3
      endif
      if(pto.le.0)then
        if(ordre.eq.'get'
     +.or.(typag.ne.solu_som.and.typag.ne.solu_elm))then
          print*,'ERREUR:',ordre,':Mauvais nom: pas retrouve !"'
     +        ,nam(1:lnam),'"'
          call dring
          return
        endif
c        print*,'SET: Cree l''objet "',nam(1:lnam),'"'
        pto=get_obj()   ! demande une place de libre dans l'ensemble des objets 
        if(pto.le.0)then
          print*,'SET:ERREUR:Trop de noms crees. Abandon'
          call dring
          return  ! si plus de place 
        endif
        lnamobj(pto)=0
        dimobj(pto)=dim
        typage(pto)=typag
        if(typcle.eq.'scal')then
          nbcobj(pto)=1
          typobj(pto)='scal'
        elseif(typcle.eq.'vect')then
          nbcobj(pto)=dimobj(pto)
          typobj(pto)='vect'
        elseif(typcle.eq.'tens')then
          nbcobj(pto)=dimobj(pto)**2
          typobj(pto)='tens'
        endif
        if(typage(pto).eq.solu_elm)then
          nbeobj(pto)=nb
          nbsobj(pto)=0
        else
          nbsobj(pto)=nb
          nbeobj(pto)=0
        endif
        call aldyalc(m,nbcobj(pto)*nb,adsol(pto),'getset adsol')      ! solution 
        if(adsol(pto).le.0)then
          print*,'SET A DETECTE UNE ERREUR D''ALLOCATION:'
          call dring
          return
        endif
        lnamobj(pto)=lnam
        namobj(pto)=nam(1:lnam)
        extrem(1,1,pto)=infini    ! extremas de la solution 
        extrem(2,1,pto)=-infini
        do i=1,nb
          if(nbcobj(pto).eq.1)then ! solution scalaire 
            extrem(1,1,pto)=min(extrem(1,1,pto),tab(i))
            extrem(2,1,pto)=max(extrem(2,1,pto),tab(i))
          endif
        enddo
      endif
         
      if(typage(pto).eq.topologie)then
c        print*,'    Type: "',typobj(pto),'"  Typage: "topologie"'
c        print*,'    Nombre de sommets: ',nbsobj(pto) 
c        print*,'    d''elements: ',nbeobj(pto)
        l=0
        do i=1,nbsobj(pto)
          do k=1,dimobj(pto)
            l=l+1 
            if(ordre.eq.'get')then
              tab(l)=xm(adcoor(pto)+l-1) 
            else
              xm(adcoor(pto)+l-1)=tab(l)
            endif
          enddo
        enddo
        if(ordre.eq.'set')then
          call qextrm(xm(adcoor(pto)),nbsobj(pto),dimobj(pto),pto)
        endif
      else
c        print*,'    Nombre de champs de la solution: ',nbcobj(pto) 
        if(typage(pto).eq.solu_elm)then
c          print*,'    Nombre de solutions: ',nbeobj(pto) 
          l=0
          do i=1,nbeobj(pto)
            do j=1,nbcobj(pto)
              l=l+1
              if(ordre.eq.'get')then
                tab(l)=xm(adsol(pto)+l-1)
              else
                xm(adsol(pto)+l-1)=tab(l)
              endif
            enddo
          enddo
        elseif(typage(pto).eq.solu_som)then
c          print*,'    Nombre de solutions: ',nbsobj(pto) 
          l=0
          do i=1,nbsobj(pto)
            do j=1,nbcobj(pto)
              l=l+1
              if(ordre.eq.'get')then
                tab(l)=xm(adsol(pto)+l-1)
              else
                xm(adsol(pto)+l-1)=tab(l)
              endif
            enddo
          enddo
        endif
      endif
      end
