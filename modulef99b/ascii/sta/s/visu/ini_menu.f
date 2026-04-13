      subroutine ini_menu
      include 'td2d.ins'
      include 'lgparam.ins'
      external pticod,mxchmp
      integer pticod,mxchmp
c ======================================================================
      integer i,nbso,pto,ptoc,nbcxso
        
      call commen('INI_MENU')
c      print*,'ini_menu'
      if(fmark.le.0)then
        ptoc=0
        call bactiv(pticod(decoration),.false.)
      else
        ptoc=ptocc(fmark)    ! pointeur sur occurence 
      endif
      if(ptoc.le.0)then
        call bactiv(pticod(visu3d),.false.)
        call bactiv(pticod(comment_voir),.false.)
        call bactiv(pticod(isovaleurs),.false.)
        call bactiv(pticod(deformee),.false.)
        call bactiv(pticod(vecteur),.false.)
        call bactiv(pticod(tenseur),.false.)

        call bonoff(pticod(no_interprete),.true.)
        call bonoff(pticod(isovaleurs),.false.)
        call bonoff(pticod(deformee),.false.)
        call bonoff(pticod(vecteur),.false.)
        call bonoff(pticod(tenseur),.false.)
        return
      endif

1     continue
      if(ptoc.ne.0)then
        pto=ptobj(ptoc)   ! pointeur sur objet 
        if(typage(pto).eq.topologie)then
           goto 10
        endif
        ptoc=nxtocc(ptoc)
        goto 1
      endif
      call instxt(outfil,'Remarque: Il faut une  nopo | geom | mail'    #FR
c     call instxt(outfil,'Remarque: We need a  nopo | geom | mail'      #GB
     +                //' | msh2 | msh3 | mesh | emc2')
      call instxt(outfil,' pour pouvoir definir des ISOVALEURS'         #FR
     + //' | des VITESSES'                                              #FR
     + //' | des DEFORMEES')                                            #FR
c     call instxt(outfil,' in order to define ISOVALUES'                #GB
c    + //' |  VECTORS FIELD'                                            #GB
c    + //' |  DEFORMATIONS FIELD')                                      #GB
      call instxt(outfil,
     +   'Il faut une msh2 | msh3 | mesh | nopo | geom | mail | emc2')  #FR
      call instxt(outfil,'Pour VISU3D ou COMMENT_VOIR')                 #FR
c    +   'We need a msh2 | msh3 | mesh | nopo | geom | mail | emc2')    #GB
c     call instxt(outfil,'For VISU3D or COMMENT_VOIR')                  #GB
      call afftxt(outfil)
      call bactiv(pticod(visu3d),.false.)
      call bactiv(pticod(comment_voir),.false.)
      call bactiv(pticod(isovaleurs),.false.)
      call bactiv(pticod(deformee),.false.)
      call bactiv(pticod(vecteur),.false.)
      call bactiv(pticod(tenseur),.false.)
      itrsdb(1,fmark)=no_interprete
      itrsdb(2,fmark)=no_interprete
      itrsdb(3,fmark)=no_interprete
      call bonoff(pticod(no_interprete),.true.)
      return
      
10    continue
      do nbso=1,3
        i=0
        ptoc=ptocc(fmark)    ! pointeur sur occurence 
12      continue
        if(ptoc.ne.0)then
          if(ptsolu(nbso,ptoc).gt.0) i=i+1   ! compte le nombre de solutions
          ptoc=nxtocc(ptoc)
          goto 12
        endif
        if(i.eq.0)then
          itrsdb(nbso,fmark)=no_interprete
        endif
      enddo
      if(dimfen(fmark).eq.3)then
        call bactiv(pticod(visu3d),.true.)
      else
        call bactiv(pticod(visu3d),.false.)
      endif
      call bactiv(pticod(comment_voir),.true.)
      ptoc=ptocc(fmark)    ! pointeur sur occurence 
11    continue
      if(ptoc.ne.0)then
        do nbso=1,3
          pto=ptsolu(nbso,ptoc)   ! pointeur sur solution 
          if(pto.gt.0)then
            if(typage(pto).ne.topologie)then
               goto 20
            endif
          endif   
        enddo
        ptoc=nxtocc(ptoc)
        goto 11
      endif
      call instxt(outfil,'Remarque: Il faut une  b | coor | ms2h'       #FR
c     call instxt(outfil,'Remarque: We need a  b | coor | ms2h'         #GB
     +       //' | ms2q | ms3h | ms3q | ms3v | ms3w | em2h | em2q')
      call instxt(outfil,' pour pouvoir definir des ISOVALEURS'         #FR
     + //' | des VITESSES'                                              #FR
     + //' | des DEFORMEES')                                            #FR
c     call instxt(outfil,' in order to define ISOVALUES'                #GB
c    + //' | VECTORS FIELD'                                             #GB
c    + //' | DEFORMATIONS FIELD')                                       #GB
      call afftxt(outfil)
      itrsdb(1,fmark)=no_interprete
      itrsdb(2,fmark)=no_interprete
      itrsdb(3,fmark)=no_interprete
      call bonoff(pticod(no_interprete),.true.)
      call bonoff(pticod(isovaleurs),.false.)
      call bonoff(pticod(deformee),.false.)
      call bonoff(pticod(vecteur),.false.)
      call bonoff(pticod(tenseur),.false.)
      call bactiv(pticod(isovaleurs),.false.)
      call bactiv(pticod(deformee),.false.)
      call bactiv(pticod(vecteur),.false.)
      call bactiv(pticod(tenseur),.false.)
      return
      
20    continue
      nbcxso=mxchmp(fmark,1) ! nombre maxi des champs des solutions potentielement affichables
      if(nbcxso.eq.0)then
        call bactiv(pticod(isovaleurs),.false.)
        call bactiv(pticod(deformee),.false.)
        call bactiv(pticod(vecteur),.false.)
        call bactiv(pticod(tenseur),.false.)
        itrsdb(1,fmark)=no_interprete
        itrsdb(2,fmark)=no_interprete
        itrsdb(3,fmark)=no_interprete
      elseif(nbcxso.eq.1)then
        call bactiv(pticod(isovaleurs),.true.)
        call bactiv(pticod(deformee),.false.)
        call bactiv(pticod(vecteur),.false.)
        call bactiv(pticod(tenseur),.false.)
        itrsdb(2,fmark)=no_interprete
        itrsdb(3,fmark)=no_interprete
      elseif(nbcxso.eq.dimfen(fmark))then
        call bactiv(pticod(deformee),.true.)
        call bactiv(pticod(vecteur),.true.)
        call bactiv(pticod(tenseur),.false.)
        itrsdb(3,fmark)=no_interprete
      elseif(nbcxso.eq.dimfen(fmark)**2)then
        call instxt(outfil,'Solution tensorielle (repere):')            #FR
c       call instxt(outfil,'Tensorial solution (repere):')              #GB
        call bactiv(pticod(tenseur),.true.)
      else
        call instxt(outfil,'Solution tensorielle etrange:')             #FR
c       call instxt(outfil,'Strange tensorial solution:')               #GB
        call instxt(outfil,
     +  'Il faut la reduire a un scalair ou a un vecteur')              #FR
c    +  'You must reduce it to a scalair or a vector')                  #GB
        call afftxt(outfil)
        call dring
        itrsdb(3,fmark)=no_interprete
      endif
      if(itrsdb(1,fmark).eq.no_interprete)then
        call bonoff(pticod(no_interprete),.true.)
      else
        call bonoff(pticod(no_interprete),.false.)
      endif
      if(itrsdb(1,fmark).eq.isovaleurs)then
        call bonoff(pticod(no_interprete),.false.)
        call bonoff(pticod(isovaleurs),.true.)
      else
        call bonoff(pticod(isovaleurs),.false.)
      endif
      if(itrsdb(2,fmark).eq.deformee)then
        call bonoff(pticod(no_interprete),.false.)
        call bonoff(pticod(deformee),.true.)
      else
        call bonoff(pticod(deformee),.false.)
      endif
      if(itrsdb(2,fmark).eq.vecteur)then
        call bonoff(pticod(no_interprete),.false.)
        call bonoff(pticod(vecteur),.true.)
      else
        call bonoff(pticod(vecteur),.false.)
      endif
      if(itrsdb(3,fmark).eq.tenseur)then
        call bonoff(pticod(no_interprete),.false.)
        call bonoff(pticod(tenseur),.true.)
      else
        call bonoff(pticod(tenseur),.false.)
      endif
      end
