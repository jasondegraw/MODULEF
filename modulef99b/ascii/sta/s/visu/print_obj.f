      subroutine print_obj(pto,ptou,extend)
      integer pto,ptou
      character*(*) extend
      include 'td2d.ins'
      include 'bds.ins'
      real valsol
      external valsol
c ======================================================================
      character*256 buf
      integer i,j,k,lbuf
      character*1 ax(3)
      character*4 typag
      character*1 dim
      real extrm(2,9)
      data ax/'X','Y','Z'/
       
      if(pto.le.0)return
      if(lnamobj(pto).le.0)return
      lbuf=0
      do i=1,len(extend)
        if(extend(i:i).ne.' ')then
          lbuf=lbuf+1
          buf(lbuf:lbuf)=extend(i:i)
        endif
      enddo  
      if(typage(pto).eq.topologie)then
        typag='topo'
      elseif(typage(pto).eq.solu_som)then
        typag='ssom'
      elseif(typage(pto).eq.solu_elm)then
        typag='selm'
      endif
      write(dim,'(i1)')dimobj(pto)
      if(lbuf.gt.0)then
        call instxt(ptou
     +    ,buf(1:lbuf)//';'//dim//','//typag//','//typobj(pto)
     +                //':'//namobj(pto)(1:lnamobj(pto)))
      else
        call instxt(ptou,dim//','//typag//','//typobj(pto)
     +                   //':'//namobj(pto)(1:lnamobj(pto)))
      endif
      if(ptou.eq.outfil)then
        write(buf,'(a,i1)')'    Dimension: ',dimobj(pto)
        call instxt(ptou,buf)
        if(typage(pto).eq.topologie)then
          call instxt(ptou,
     +      '    Type: "'//typobj(pto)//'"  Typage: "topologie"')
          write(buf,'(a,i9,a,i9)')
     +    '    Nombre de sommets: ',nbsobj(pto)                         #FR
c    +    '    Number of vertex : ',nbsobj(pto)                         #GB
     +   ,'   d''elements: ',nbeobj(pto)                                #FR
c    +   ,'   of elements: ',nbeobj(pto)                                #GB
          call instxt(ptou,buf)
          call instxt(ptou,'    Encombrement:')                         #FR
c         call instxt(ptou,'    Size        :')                         #GB
          do i=1,dimobj(pto)
            write(buf,'(A,A,A,1P,G13.6,A,1P,G13.6)')
     +      '    ',ax(i),' min=',extrem(1,i,pto),' max=',extrem(2,i,pto)
            call instxt(ptou,buf)
          enddo
          if(typobj(pto).eq.'fonc')then
            if(chfobj(pto).eq.courbe_fonc)then
              buf='    Fonction  Courbe'                                #FR
c             buf='    Function curve  '                                #GB
            else
              buf='    Fonction Surface'                                #FR
c             buf='    Function Surface'                                #GB
            endif
            if(tyfobj(pto).eq.cartesienne_fonc)then
              call instxt(outfil,buf(1:20)//' Cartesienne')             #FR
c             call instxt(outfil,buf(1:20)//' Cartesian  ')             #GB
            elseif(tyfobj(pto).eq.spherique_fonc)then
              call instxt(outfil,buf(1:20)//' Spherique')               #FR
c             call instxt(outfil,buf(1:20)//' Spherical')               #GB
            elseif(tyfobj(pto).eq.cylindrique_fonc)then
              call instxt(outfil,buf(1:20)//' Cylindrique')             #FR
c             call instxt(outfil,buf(1:20)//' Cylindrical')             #GB
            endif
            do k=1,dimobj(pto)
              if(leqobj(k,pto).gt.0)then
                write(buf,'(a,i1,a)')
     +            '    Equation ',k
     +           ,' ="'//equobj(k,pto)(1:leqobj(k,pto))//'"'
                call instxt(ptou,buf)
              endif
            enddo
            do k=1,2
              write(buf,'(3(A,1P,G13.6))')
     +        '    Min=',mipobj(k,pto)
     +        ,' Max=',mapobj(k,pto),' Step=',stpobj(k,pto)
              call instxt(ptou,buf)
            enddo
          endif
        else
          do i=1,9
            extrm(1,i)=infini
            extrm(2,i)=-infini
          enddo
          if(typage(pto).eq.solu_elm)then
            call instxt(ptou,
     +     '    Type: "'//typobj(pto)//'"  Typage: "solution elements"')
            write(buf,'(a,i9)')'    Nombre de solutions: ',nbeobj(pto)  #FR
c           write(buf,'(a,i9)')'    Number of solutions: ',nbeobj(pto)  #GB
            call instxt(ptou,buf)
            write(buf,'(a,i6)')'    Nombre de champs de la solution: '  #FR
c           write(buf,'(a,i6)')'    Number of fields of    solution: '  #GB
     +      ,nbcobj(pto) 
            call instxt(ptou,buf)
c           extrema de la solution
            do i=1,nbeobj(pto)
              do j=1,nbcobj(pto)
                extrm(1,j)=min(extrm(1,j),
     +             valsol(i,j,xm(adsol(pto)),nbcobj(pto),nbeobj(pto)))
                extrm(2,j)=max(extrm(2,j),
     +             valsol(i,j,xm(adsol(pto)),nbcobj(pto),nbeobj(pto)))
              enddo
            enddo
          elseif(typage(pto).eq.solu_som)then
            call instxt(ptou,
     +      '    Type: "'//typobj(pto)//'"  Typage: "solution sommets"')#FR
c    +      '    Type: "'//typobj(pto)//'"  Typage: "vertex solutions"')#GB
            write(buf,'(a,i9)')'    Nombre de solutions: ',nbsobj(pto)  #FR
c           write(buf,'(a,i9)')'    Number of solutions: ',nbsobj(pto)  #GB
            call instxt(ptou,buf)
            write(buf,'(a,i6)')'    Nombre de champs de la solution: '  #FR
c           write(buf,'(a,i6)')'    Number of fields       solution: '  #GB
     +      ,nbcobj(pto) 
            call instxt(ptou,buf)
c           extrema de la solution
            do i=1,nbsobj(pto)
              do j=1,nbcobj(pto)
                extrm(1,j)=min(extrm(1,j),
     +             valsol(i,j,xm(adsol(pto)),nbcobj(pto),nbsobj(pto)))
                extrm(2,j)=max(extrm(2,j),
     +             valsol(i,j,xm(adsol(pto)),nbcobj(pto),nbsobj(pto)))
              enddo
            enddo
          else
            write(buf,'(a,i9)')'typage    INCONNU?????...:',typage(pto) #FR
c           write(buf,'(a,i9)')'UNKNOWN  typage  ?????...:',typage(pto) #GB
            call instxt(ptou,buf)
            return
          endif
          do i=1,nbcobj(pto)
            write(buf,'(a,i1,a,1P,G13.6,a,1P,G13.6)')
     +      '        champs ',i,'  min=',extrm(1,i),'  max=',extrm(2,i) #FR
c    +      '        fields ',i,'  min=',extrm(1,i),'  max=',extrm(2,i) #GB
            call instxt(ptou,buf)
          enddo
        endif       
      endif
      end

