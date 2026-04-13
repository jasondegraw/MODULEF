      subroutine ini_coul
c     initialise la table de couleur
       include 'td2d.ins'
c===============================================================================
      integer i,ip1,indx,res
      integer n

      if(nbcolo.gt.8)then ! terminal couleur 
        if(.not.tmodif)then 
c          print*,'INI_COUL: table de couleur non modifiable'
          return
        endif 
        if(nbcolo.gt.255)then
          call zcolor(r(256),v(256),b(256),nbcolo-255)
        endif
        n=min(13,((nbcolo-1)-8)/19)
        indx=1
        do i=1,6
         ip1=i+1
         if(ip1.gt.6)ip1=1
         call interpol_col(colors(1,i),colors(1,ip1)
     +                ,r,v,b,n,nbcolo,indx,.true.,.false.)
        enddo
        do i=1,6    ! les 6 rayons : blanc ---> couleur
          call interpol_col(colors(1,i),colors(1,white)
     +                ,r,v,b,n,nbcolo,indx,.false.,.false.)
        enddo
        do i=1,6    ! les 6 droites: noir --> couleur
          call interpol_col(colors(1,i),colors(1,black)
     +                ,r,v,b,n,nbcolo,indx,.false.,.false.)
        enddo 
c       la droite des gris
        call interpol_col(colors(1,white),colors(1,black)
     +                ,r,v,b,n,nbcolo,indx,.true.,.true.)
        call settbc(r,v,b,0,nbcolo-1,res)
      endif
      end

