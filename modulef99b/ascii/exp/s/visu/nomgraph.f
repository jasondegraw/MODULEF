      subroutine nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +  ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle,nam,lnam,nbnam,mxexp
     +   ,iparam,xpto,typag)
      include 'td2d.ins'
      integer sizmem
      integer mem(sizmem),stack(mxstk),debstr(mxstk),finstr(mxstk)
      integer typstk(mxstk)
      integer ptstk
      character*1 indir
      integer deb1,fin1,nbpara
      character*1 dimc
      character*4 stypcle,typcle
      integer nbnam,mxexp
      character*128 nam(mxexp)
      integer lnam(mxexp)
      integer iparam,xpto(mxexp),typag
      external motcle
      character*32 motcle
        
      integer l,dim,pt1,pto,indx
      character*32 buf
      character*128 gnam
      integer lgnam
        
      dim=3
      dimc='3'
      typcle='msh2'
      stypcle='topo'
1     continue
      if(iparam.le.nbpara)then
        if(typstk(ptstk-nbpara+iparam).ne.chaine)then
          buf=motcle(stack(ptstk-nbpara+iparam),l)
        else
          buf=' '
        endif
c        print*,' NOMGRAPH:  iparam=',iparam,'  buf="',buf(1:22),'"'
c     +        ,' mxexp=',mxexp
        if( buf.eq.'msh2'
     +  .or.buf.eq.'msh3'
     +  .or.buf.eq.'mesh'
     +  .or.buf.eq.'emc2'
     +  .or.buf.eq.'nopo'
     +  .or.buf(1:4).eq.'fonc')then
          typcle=buf
          stypcle='topo'
          if(typcle(1:4).eq.'fonc')then
            typcle='fonc'
          elseif(typcle.eq.'emc2')then
            dimc='2'
            dim=2
          endif
          iparam=iparam+1
          goto 1
        elseif(buf.eq.'bb  ')then
          typcle='sd_b'
          if(stypcle.eq.'topo')then
            stypcle='ssom'
          endif
          iparam=iparam+1
          goto 1
        elseif(buf.eq.'ssom'
     +     .or.buf.eq.'selm')then
          stypcle=buf
          if(typcle.eq.'msh2')then
            typcle='sd_b'
          endif
          iparam=iparam+1
          goto 1
        elseif(buf.eq.'D1')then
          dimc='1'
          dim=1
          iparam=iparam+1
          goto 1
        elseif(buf.eq.'D2')then
          dimc='2'
          dim=2
          iparam=iparam+1
          goto 1
        elseif(buf.eq.'D3')then
          dimc='3'
          dim=3
          iparam=iparam+1
          goto 1
        elseif(buf.eq.'scal'
     +    .or.buf.eq.'vect'
     +    .or.buf.eq.'tens')then
          typcle=buf
          if(stypcle.eq.'topo')then
            stypcle='ssom'
          endif
          iparam=iparam+1
          goto 1
        elseif(buf.eq.'all')then
          typcle='all'
          stypcle='all'
          iparam=iparam+1
          return
        else   ! le nom en dernier
          call getchn(mem,sizmem,stack,mxstk,debstr,finstr
     +               ,ptstk-nbpara+iparam
     +               ,indir,deb1,fin1,gnam,lgnam)
        endif
      endif
      nbnam=0
      if(mxexp.gt.1)then
        call expnd(gnam(1:lgnam),nam,nbnam,lnam,mxexp,outfil)
      endif
      if(nbnam.le.0)then
        nbnam=1
        nam(nbnam)(1:)=gnam(1:lgnam)
        lnam(nbnam)=lgnam
      endif
      if(stypcle.eq.'topo')then
        typag=topologie
      elseif(stypcle.eq.'ssom')then
        typag=solu_som
      elseif(stypcle.eq.'selm')then
        typag=solu_elm
      endif
       
c      print*,' nbobj=',nbobj 
      do indx=1,nbnam
        pt1=0
        do pto=1,nbobj 
c          print*,' pto=',pto,' lnamobj=',lnamobj(pto)
          if(lnamobj(pto).gt.0)then
c            print*,'namobj="',namobj(pto)(1:lnamobj(pto)),'"'
c            print*,'   nam="',nam(indx)(1:lnam(indx)),'"'
c            print*,'   pt1=',pt1,' indx=',indx,' nbnam=',nbnam 
c     +                  ,' nbobj=',nbobj,' lnam=',lnam(indx)
            if(namobj(pto)(1:lnamobj(pto)).eq.nam(indx)(1:lnam(indx)))
     +      then
              if(pt1.eq.0)then
                pt1=pto
              else
                print*,'Ambiguite de nom:"',nam(indx)(1:lnam(indx)),'"'
     +              ,'  pto=',pto
     +              ,' pt1=',pt1
                print*,'  NOMGRAPH: dimc= ',dimc,' stypcle= ',stypcle
     +          ,' typcle= ',typcle,' nam="',nam(indx)(1:lnam(indx)),'"'
     +          ,' iparam=',iparam,' typag=',typag
                print*,'  typobj(pto)=',typobj(pto)
     +             ,' typobj(pt1)=',typobj(pt1)
                print*,'  typage(pto)=',typage(pto)
     +              ,' typage(pt1)=',typage(pt1)
                print*,'  dimobj(pto)=',dimobj(pto)
     +              ,' dimobj(pt1)=',dimobj(pt1)
                if(  dimobj(pt1).ne.dimobj(pto)
     +          .and.dimobj(pto).eq.dim)then
                  pt1=pto
                elseif(typobj(pt1).ne.typobj(pto)
     +          .and.  typobj(pto).eq.typcle)then
                  pt1=pto
                elseif(typage(pt1).ne.typage(pto)
     +          .and.  typage(pto).eq.typag)then
                  pt1=pto
                endif
                print*,'On a choisi pt1=',pt1
              endif
            endif
          endif
        enddo
        pto=pt1
        if(pto.gt.0)then
          dimc='3'
          dim=dimobj(pto)
          if(dim.eq.2)then
            dimc='2'
          endif
          typcle=typobj(pto)
          typag=typage(pto)
          if(typag.eq.topologie)then
            stypcle='topo'
          elseif(typag.eq.solu_som)then
            stypcle='ssom'
          elseif(typag.eq.solu_elm)then
            stypcle='selm'
          endif
c          print*,'NOMGRAPH: a trouve:"',nam(indx)(1:lnam(indx))
c                ,'"  pto=',pto,' lnam=',lnam(indx)
c          print*,'          typobj  ="',typobj(pto),'"'
c          print*,'          typcle  ="',typcle,'"'
c          print*,'          typage  =',typage(pto)
c          print*,'          typag   =',typag
c          print*,'          stypcle ="',stypcle,'"'
c          print*,'          dimobj  =',dimobj(pto)
c          print*,'          dim     =',dim
c          print*,'          dimc    ="',dimc,'"'
c        else
c           print*,'NOMGRAPH: N''A PAS TROUVE:"',nam(indx)(1:lnam(indx))
c     +       ,'"  pto=',pto
c     +        ,' lnam=',lnam(indx)
c          print*,'          typcle  ="',typcle,'"'
c          print*,'          typag   =',typag
c          print*,'          stypcle ="',stypcle,'"'
c          print*,'          dim     =',dim
c          print*,'          dimc    ="',dimc,'"'
        endif
        xpto(indx)=pto
      enddo
      end
