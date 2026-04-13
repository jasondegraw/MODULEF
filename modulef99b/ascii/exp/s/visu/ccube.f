      subroutine ccube(ptf,ordre)
      integer ptf,ordre
c     ordre=-1 face cachees
c     ordre= 1 face vue
c     ordre= 0 face cachees et vues
       include 'td2d.ins'
c=========================================================================================
      integer i,j,k,l,fa(4,6),ar(2,12)
      real pp(3,8)
      logical flga(12)
      data pp/0.,0.,0.
     +       ,1.,0.,0.
     +       ,1.,1.,0.
     +       ,0.,1.,0.
     +       ,0.,0.,1.
     +       ,1.,0.,1.
     +       ,1.,1.,1.
     +       ,0.,1.,1. /
c     numero des aretes des 6 faces
      data fa/
     +        2,11,6,10
     +       ,9,8,12,4
     +       ,3,12,7,11
     +       ,1,10,5,9
     +       ,5,6,7,8
     +       ,4,3,2,1 /
c     numero des sommets des 12 aretes
      data ar/1,2 ,2,3 ,3,4 ,4,1 
     +       ,5,6 ,6,7 ,7,8 ,8,5
     +       ,1,5 ,2,6 ,3,7 ,4,8 /
       
      do i=1,12
        flga(i)=.false.
      enddo
      do k=1,3
        if(pobs(k,ptf)-pvu(k,ptf).gt.0.)then
          l=2*k-1    ! face avant 
        else
          l=2*k      ! face arriere 
        endif
        do j=1,4
          flga(fa(j,l))=.true.
        enddo
      enddo
             
      call commen('Debut box entourant objet')
      call drw3tx(0.4,0.,0)
      call ctrtxt(0.5,0.5)
      call thick(0.01)
      do i=1,12
        if(flga(i))then  ! faces vues 
          if(ordre.lt.0)goto 1
          call draw3(0)
        else             ! faces cachees 
          if(ordre.gt.0)goto 1
          call draw3(2)
        endif
        call mov3to(pp(1,ar(1,i)),pp(2,ar(1,i)),pp(3,ar(1,i)))
        call lin3to(pp(1,ar(2,i)),pp(2,ar(2,i)),pp(3,ar(2,i)))
        if(i.eq.1)then
          call txt3d('O ',2,pp(1,ar(1,i)),pp(2,ar(1,i)),pp(3,ar(1,i)))
          call txt3d('X ',2,pp(1,ar(2,i)),pp(2,ar(2,i)),pp(3,ar(2,i)))
        elseif(i.eq.4)then
          call txt3d('Y ',2,pp(1,ar(1,i)),pp(2,ar(1,i)),pp(3,ar(1,i)))
        elseif(i.eq.9)then
          call txt3d('Z ',2,pp(1,ar(2,i)),pp(2,ar(2,i)),pp(3,ar(2,i)))
        endif
1       continue
      enddo
      call ctrtxt(0.,0.)
      call commen('Fin box entourant objet')
      end
