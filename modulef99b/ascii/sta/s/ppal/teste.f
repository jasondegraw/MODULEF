      program teste

      integer dev,pari(10),paro(10),i
      character*80 string
       real x,y
      data x/0.0/, y/0.0/

      dev=0
      print *,'DEBUT TESTE',cos(0.0),sin(0.)
      call defdev(dev, pari, paro, string)
      print *,cos(1.),sin(0.)
      call drw3tx(0.5,0.,0)
      print *,cos(1.),sin(0.)
      call txt2d('1',1,x,y)
      print *,cos(1.),sin(0.)
      do i=1,5
        x=x+1
        y=y+1
        print*,' i=',i,' x=',x,' y=',y
        call txt2d('2',1,x,y)
      enddo
      print *,cos(1.),sin(0.)
      call draw3(0)
      call enddev(dev)
      end
