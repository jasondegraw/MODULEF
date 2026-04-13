      subroutine ini_fonction
       include 'td2d.ins'
c ====================================================================== 
      integer k,ptoc
            
      call commen('INI_FONCTION')
c      print*,'INI_FONCTION'
      if(fmark.le.0)return
      lequa(1)=1
      equa(1)='1'
      lequa(2)=1
      equa(2)='2'
      lequa(3)=1
      equa(3)='3'
      lnamf=5
      namf='bidon'
      do k=1,2
        minp(k)=0.
        maxp(k)=2.*pi
        stepp(k)=pi/16.
      enddo
      dimf=2
      choixf=courbe_fonc
      typf=cartesienne_fonc

      ptoc=ptocc(fmark)
      ptofon=0
1     continue
      if(ptoc.gt.0)then
        ptofon=ptobj(ptoc)
        if(ptofon.gt.0)then
          if(typobj(ptofon).eq.'fonc')then
            typf=tyfobj(ptofon)
            choixf=chfobj(ptofon)
            lnamf=lnamobj(ptofon)
            namf=namobj(ptofon)(1:lnamf)
            do k=1,3
              lequa(k)=leqobj(k,ptofon)
              equa(k)=equobj(k,ptofon)
            enddo
            do k=1,2
              minp(k)=mipobj(k,ptofon) 
              maxp(k)=mapobj(k,ptofon) 
              stepp(k)=stpobj(k,ptofon)
            enddo
            dimf=dimobj(ptofon)
            call ini_fonc_aff
            return
          endif
        endif
        ptoc=nxtocc(ptoc)
        goto 1
      endif
      call ini_fonc_aff
      end
