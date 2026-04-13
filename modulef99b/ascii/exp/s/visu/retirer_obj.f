      logical function retirer_obj(chaine1,ptf,ptoc,flag)
      character*(*) chaine1
      integer ptf,ptoc
      logical flag
c     retire l'occurence d'un objet a la fenetre ptf
c     si flag messages
      include 'td2d.ins'
      external find_obj,longg
      integer  find_obj,longg
c ======================================================================
      integer pto,pptoc,i1,i2,l1,ptoc1,dim,typag,nbso
      character*4 typob
      character*128 buf
        
      retirer_obj=.true. 
      l1=longg(chaine1)
      if(l1.gt.0)then
c        print*,'RETIRER_OBJ de "',chaine1(1:l1),'"'
        if(chaine1.eq.'all')goto 100

        if( chaine1(1:5).eq.'objet'
     +  .or.chaine1(1:5).eq.'solut'
     +  )then
          i1=7
        else
          i1=1
        endif
        i2=i1+12
        read(chaine1(i1:i1),'(i1)')dim
        if(chaine1(i1+2:i1+5).eq.'topo')then
          typag=topologie
        elseif(chaine1(i1+2:i1+5).eq.'ssom')then
          typag=solu_som
        elseif(chaine1(i1+2:i1+5).eq.'selm')then
          typag=solu_elm
        endif
        typob=chaine1(i1+7:i1+10)
c        print*,'retirer',i1,i2
c        print*,'"',chaine1(1:l1),'"'
c        print*,'"',chaine1(i2:l1),'"'
c        print*,'"',typob,'"'
c        print*,'"',chaine1(i1+2:i1+5),'"'
        if(find_obj(chaine1(i2:l1),typob,typag,dim)
     +  .ne.0)then
          buf=chaine1
          call instxt(outfil,'RETIRER_OBJ:"'//  
     +    buf(1:l1)//'" est bien present')                              #FR
c    +    buf(1:l1)//'" is present')                                    #GB
          call afftxt(outfil)
          goto 100
        endif
        if(flag)then
          buf=chaine1
          call instxt(outfil,'RETIRER_OBJ:"'//
     +            buf(1:l1)//'" n''existe pas')                         #FR
c    +            buf(1:l1)//'" does not existe')                       #GB
          call afftxt(outfil)
          call dring
        endif
        retirer_obj=.false.
        return
      else
        if(flag)then
          call instxt(outfil
     +     ,'ERREUR:RETIRER_OBJ:Mauvais nom: il est vide!')             #FR
c    +     ,'ERREUR:RETIRER_OBJ:Bad name: it is empty!')                #GB
          call afftxt(outfil)
          call dring
        endif
        retirer_obj=.false.
        return
      endif

100   continue
      if(ptoc.ne.0)then
        pto=ptobj(ptoc)
        if(pto.gt.0)then
          if(namobj(pto)(1:lnamobj(pto))
     +        .eq.chaine1(i2:l1)
     +    .and.typobj(pto).eq.typob
     +    .and.typage(pto).eq.typag
     +    .and.dimobj(pto).eq.dim
     +    .or. chaine1.eq.'all'
     +    )then  ! on a bien retrouver le nom dans l'occurence 
            ptsolu(1,ptoc)=0
            ptsolu(2,ptoc)=0
            ptsolu(3,ptoc)=0
            ptobj(ptoc)=0
            ptlcur(ptoc)=0
            itrsdb(1,ptf)=no_interprete
            itrsdb(2,ptf)=no_interprete
            itrsdb(3,ptf)=no_interprete
            ptoc1=ptocc(ptf)
            pptoc=0 ! occurence precedente pour liberer l'occurence
300         continue
            if(ptoc1.gt.0)then
              if(ptoc1.ne.ptoc)then
                pptoc=ptoc1
                ptoc1=nxtocc(ptoc1)
                goto 300
              endif
            endif
            if(pptoc.ne.0)then
              nxtocc(pptoc)=nxtocc(ptoc)
            else
              ptocc(ptf)=nxtocc(ptoc)
            endif
            ptobj(ptoc)=0
            ptsolu(1,ptoc)=0
            ptsolu(2,ptoc)=0
            ptsolu(3,ptoc)=0
            itrsdb(1,ptf)=no_interprete
            itrsdb(2,ptf)=no_interprete
            itrsdb(3,ptf)=no_interprete
            nxtocc(ptoc)=freocc
            freocc=ptoc
            return
          endif
        endif
        do nbso=1,3
          pto=ptsolu(nbso,ptoc)
          if(pto.gt.0)then
            if(namobj(pto)(1:lnamobj(pto))
     +               .eq.chaine1(i2:l1)
     +      .and.typobj(pto).eq.typob
     +      .and.typage(pto).eq.typag
     +      .and.dimobj(pto).eq.dim
     +      )then
              ptsolu(nbso,ptoc)=0
              itrsdb(nbso,ptf)=no_interprete
              return
            endif
          endif
        enddo
        ptoc=nxtocc(ptoc)
        goto 100
      endif
      if(flag)then
       call instxt(outfil,'RETIRER_OBJ:'//
     + ' L''objet n''est pas dans la fenetre marquee')                  #FR
c    + ' The object is not in the marked window')                       #GB
        call afftxt(outfil)
        call dring
      endif
      retirer_obj=.false.
      end
