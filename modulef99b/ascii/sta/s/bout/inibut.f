      subroutine inibut
c     initialisation des boutons
      include 'boutons.ins'
c ======================================================================
      integer i,tab(16)
      
c      verbose=.false.
      nbbut=0
      nligtx=mxpast ! les premieres lignes sont reservees au past buffer 
      nbpast=0      ! aucune lignes d'utiles dans le past buffer ( il est vide ) 
      ptpast=1   
      pppast=ptpast
      call szscrn(ecran(1),ecran(2),ecran(3),ecran(4))
      do i=1,maxtxt
        lligtx(i)=0 ! lignes de 0 caracteres 
        llnum(i)=0  ! pas de numero de ligne 
      enddo
      do i=1,maxite
        butcol(i)=1
        siztxt(i)=0.6
      enddo
      do i=1,maxcol
        tcbut(1,i)=0
        tcbut(2,i)=1
        tcbut(3,i)=1
        tcbut(4,i)=0
      enddo
      lgstat=init
      call inqcur(existc)  ! ya at'il un curseur? 
      if(.not.existc)then
        call wchars(
     +      'INIBUT:ATTENTION IL N''Y A PAS DE SOURIS POUR CE DEVICE')  #FR
c    +      'INIBUT:WARNING THERE IS NO MOUSE FOR THAT DEVICE')         #GB
        call wchars('le SOFT DE BOUTONS NE POURRA PAS FONCTIONNER!!!')  #FR
c       call wchars('this SOFTWARE COULD NOR RUN PROPERLY!!!')          #GB
        nbmous=0
        return
      endif
      call inqcrc(nbmous,tab)
      do i=1,nbmous    ! code des boutons de la souris 
        mouse(i)=char(tab(i))
      enddo
      end

