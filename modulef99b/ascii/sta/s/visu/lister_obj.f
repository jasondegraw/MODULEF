      subroutine lister_obj(ptou)
      integer ptou
      include 'td2d.ins'
c ======================================================================
      integer nbso,pto,ptoc,ptf,i
      character*131 buf
           
c      print*,'lister_obj: ptou=',ptou 
      if(ptou.eq.outfil)then
        call instxt(ptou,'************** OBJETS CHARGES **************')#FR
c       call instxt(ptou,'************** OBJECT LOAD **************')   #GB
      else
c       il faut netoyer  ptoutbd  !!!!
        call razout(ptoutbd)
c       il faut netoyer  ptoutocc !!!!
        call razout(ptoutocc)
      endif
      do pto=1,nbobj
        if(ptou.eq.outfil)then
          call print_obj(pto,ptou,' ')
        else
          call print_obj(pto,ptoutbd,' ')
        endif
      enddo
      if(fmark.le.0)then
        call instxt(outfil,
     +   'LISTER OBJET: WARNING: PAS DE FENETRE MARQUEE')               #FR
c    +   'LISTER OBJET: WARNING: NO WINDOW MARKED')                     #GB
        call afftxt(outfil)
        call dring
        return
      endif
       
      do i=1,level
        ptf=stkfen(i)
        if(ptf.eq.fmark)then
          if(ptou.eq.outfil)then
            call instxt(ptou,
     +               '******* OBJET DE LA FENETRE MARQUEE *******')     #FR
c    +               '******* OBJECTS IN THE MARKED WINDOW *******')    #GB
          else
            call instxt(ptoutocc,'----------------------------')
          endif
        else
          if(ptou.eq.outfil)then
            write(buf,'(a,i2,a)')
     +             '******* OBJETS DE LA FENETRE NUMERO:',i             #FR
c    +             '******* OBJECTS IN THE WINDOW NUMBER:',i            #GB
     +             ,' ********'
            call instxt(ptou,buf)
          else
            goto 999
          endif
        endif
      ptoc=ptocc(ptf)
1     continue
      if(ptoc.ne.0)then
        pto=ptobj(ptoc)
        if(ptou.eq.outfil)then
          call print_obj(pto,ptou,'objet')
        else
          call print_obj(pto,ptoutocc,'objet')
        endif
        do nbso=1,3
          pto=ptsolu(nbso,ptoc)
          if(ptou.eq.outfil)then
            call print_obj(pto,ptou,'solut')
          else
            call print_obj(pto,ptoutocc,'solut')
          endif
        enddo
        if(ptou.eq.outfil)then
          call instxt(ptou,'----------------------------')
        else
          call instxt(ptoutocc,'----------------------------')
        endif
        ptoc=nxtocc(ptoc)
        goto 1
      endif
999   continue
      enddo
      if(ptou.eq.outfil)then
        call afftxt(ptou)
      else
        call afftxt(ptoutbd)
        call afftxt(ptoutocc)
      endif
      end
