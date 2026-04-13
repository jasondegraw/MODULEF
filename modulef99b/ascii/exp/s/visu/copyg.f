       subroutine copyg(dimc,stypcle,typcle,nam1,lnam1
     + ,pto,typag,nam2,lnam2,dimc2)
       character*1 dimc
       character*4 stypcle,typcle
       character*(*) nam1,nam2
       integer lnam1,lnam2,pto,typag
       character*2 dimc2
      external get_obj,aldysz
      integer  get_obj,aldysz
      include 'td2d.ins'
      include 'bds.ins'
c ======================================================================
       integer i,j,k,l,dim2,pto2,status,nb,l1,l2
       character*256 buf

c      print*,'COPY  dimc= ',dimc,' stypcle= ',stypcle
c     +      ,' typcle= ',typcle,' nam1="',nam1(1:lnam1),'"'
c     +      ,' typag=',typag,' pto=',pto
c      print*,'  DANS  nam2="',nam2(1:lnam2),'"  dimc2=',dimc2
      
      if(pto.le.0)then
        call instxt(outfil,'COPY:ERREUR:L''OBJET INITIAL N''EXISTE PAS')#FR
c       call instxt(outfil,'COPY:ERREUR:INITIAL OBJECT DOES NOT EXISTE')#GB
        buf=nam1(1:lnam1)
        call instxt(outfil,' OBJET= "'//buf(1:lnam1)//'"')
        call afftxt(outfil)
        call dring
        return
      endif
      if(dimc2.eq.'D1')then
        dim2=1
      elseif(dimc2.eq.'D2')then
        dim2=2
      elseif(dimc2.eq.'D3')then
        dim2=3
      else
        dim2=dimobj(pto)
      endif
c      print*,'COPY: Cree l''objet "',nam2(1:lnam2),'"'
      pto2=get_obj()   ! demande une place de libre dans l'ensemble des objets 
      if(pto2.le.0)then
        call instxt(outfil,'COPY:ERREUR:Trop de noms crees. Abandon')   #FR
c       call instxt(outfil,'COPY:ERREUR:Too many names. We leave')      #GB
        call afftxt(outfil)
        call dring
        return  ! si plus de place 
      endif
      lnamobj(pto2)=lnam2
      namobj(pto2)=nam2(1:lnam2)
      dimobj(pto2)=dim2
      typage(pto2)=typage(pto)
      typobj(pto2)=typobj(pto)
      nbcobj(pto2)=nbcobj(pto)
      nbeobj(pto2)=nbeobj(pto)
      nbsobj(pto2)=nbsobj(pto)
      do k=1,3
        extrem(1,k,pto2)=extrem(1,k,pto)
        extrem(2,k,pto2)=extrem(2,k,pto)
      enddo
         
      if(typage(pto2).eq.topologie)then
c        print*,'    Type: "',typobj(pto2),'"  Typage: "topologie"'
c        print*,'    Nombre de sommets: ',nbsobj(pto2) 
c        print*,'    d''elements: ',nbeobj(pto2)
        call alloc_obj(pto2,status)
        if(status.ne.0)then
          call instxt(outfil,'COPY A DETECTE UNE ERREUR D''ALLOCATION'  #FR
     +          //' POUR LA TOPOLOGIE')                                 #FR
c         call instxt(outfil,'COPY  DETECT A ERROR IN ALLOCATOR'        #GB
c    +          //' FOR THE TOPOLOGY')                                  #GB
          goto 20000
        endif
        l1=0
        l2=0
        do i=1,nbeobj(pto)
          do k=1,4
            l1=l1+1
            m(adsom(pto2)+l1-1)=m(adsom(pto)+l1-1)
            m(advoi(pto2)+l1-1)=m(advoi(pto)+l1-1)
          enddo
          m(adflg(pto2)+i-1)=m(adflg(pto)+i-1)
          m(adorig(pto2)+i-1)=m(adorig(pto)+i-1)
          m(adnume(pto2)+i-1)=m(adnume(pto)+i-1)
          m(adrefe(pto2)+i-1)=m(adrefe(pto)+i-1)
          do k=1,2
            l2=l2+1
            m(adreff(pto2)+l2-1)=m(adreff(pto)+l2-1)
          enddo
          m(adtyp(pto2)+i-1)=m(adtyp(pto)+i-1)
        enddo
        l1=0
        do i=1,nbsobj(pto2)
          m(adrefs(pto2)+i-1)=m(adrefs(pto)+i-1)
        enddo
        call copyc(xm(adcoor(pto2)),dimobj(pto2)
     +            ,xm(adcoor(pto)),dimobj(pto) ,nbsobj(pto2))
        call qextrm(xm(adcoor(pto2)),nbsobj(pto2),dimobj(pto2),pto2)
      else
        nb=aldysz(m,adsol(pto))
        call aldyalc(m,nb,adsol(pto2),'copyg adsol')      ! solution 
        if(adsol(pto2).le.0)then
          call instxt(outfil,'COPY A DETECTE UNE ERREUR D''ALLOCATION'  #FR
     +          //' POUR LA SOLUTION')                                  #FR
c         call instxt(outfil,'COPY DETECT A ERROR IN ALLOCATING'        #GB
c    +          //' OF THE SOLUTION')                                   #GB
          goto 20000
        endif
        l=0
        do i=1,nb
          l=l+1
          xm(adsol(pto2)+l-1)=xm(adsol(pto)+l-1)
        enddo
      endif
      return

20000 continue ! erreurs d'allocation 
      call instxt(outfil,' ON DESALOUE')                                #FR
c     call instxt(outfil,' WE DEALLOCATE')                              #GB
      call afftxt(outfil)
      call dring
      lnamobj(pto)=0
      call de_alloc(pto)
      end
