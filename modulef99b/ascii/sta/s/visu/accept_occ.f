      logical function accept_occ(nom,typ,ptob,ptoc)
      character*4 typ
      character*(*) nom
      integer ptob,ptoc
c     teste si l'occurence typ,nom est acceptable
c     ptob = pointeur sur l'objet nom,typ
c     ptoc=pointeur sur occurence a laquelle on ajoute l'objet ptob
c     on accepte pour une dimension fixee:
c          <*msh3> <*msh2> <*emc2> <*mesh> differentes
c          <nopo> <nopo,b>
c          <geom> <geom,b>
c          <mail,coor> <mail,coor,b>
      include 'td2d.ins'
c ======================================================================
      integer lnom3
      character*64 nom3
      character*4  typ3
      integer pt,ptb
      integer dim3
      character*256 buf
        
      accept_occ=.false. ! refuse par defaut
      typ3=typobj(ptob)
      lnom3=lnamobj(ptob)
      nom3(1:lnom3)=namobj(ptob)(1:lnom3)
      dim3=dimobj(ptob)
      if(dim3.ne.dimfen(fmark).and.ptocc(fmark).gt.0
     +.and.(typage(ptob).eq.topologie.or.nbcobj(ptob).ne.1))then
        call instxt(outfil,'ACCEPT_OCC:ERREUR: dimensions incoherentes')#FR
c       call instxt(outfil,'ACCEPT_OCC:ERROR: wrong dimensions ')       #GB
        write(buf,'(a,i1)')
     +  '  Les autres objets ont une dimension de: '                    #FR
c    +  '  Other objects have a dimension of: '                         #GB
     +   ,dimfen(fmark)
        call instxt(outfil,buf)
        write(buf,'(a,i1)')
     +  '  L''objet '//typ3//':'//nom3(1:lnom3)//' a une dimension de: '#FR
c    +  '  Object '//typ3//':'//nom3(1:lnom3)//' has a dimension of:'   #GB
     +    ,dim3
        call afftxt(outfil)
        call dring
        return
      endif
      if( typage(ptob).ne.topologie)then
       if(ptoc.le.0)then
          call instxt(outfil,'ACCEPT_OCC:Il faut d''abord inserer une:')#FR
c         call instxt(outfil,'ACCEPT_OCC:You first must insert a:')     #GB
          call instxt(outfil,'  nopo | mail | geom | msh2 | msh3 | emc2'
     +                   //' | mesh (topologie)')
          call afftxt(outfil)
          call dring
          print*,'nom="',nom,'"  typ="',typ,'"'
          print*,'ptob=',ptob,' ptoc=',ptoc
          print*,'nom3="',nom3(1:lnom3),'" typ3=',typ3,' dim3=',dim3
          return
       elseif(ptobj(ptoc).le.0)then
          call instxt(outfil,'ACCEPT_OCC:Il faut d''abord inserer une:')#FR
c         call instxt(outfil,'ACCEPT_OCC:You first must insert a:')     #GB
          call instxt(outfil,'   nopo | mail | geom  (topologie)')
          call afftxt(outfil)
          call dring
          print*,'nom="',nom,'"  typ="',typ,'"'
          print*,'ptob=',ptob,' ptoc=',ptoc
          print*,'nom3="',nom3(1:lnom3),'" typ3=',typ3,' dim3=',dim3
          return
       else
         if(nbeobj(ptob).ne.nbeobj(ptobj(ptoc))
     +     .and.nbsobj(ptob).ne.nbsobj(ptobj(ptoc)) )then
           call instxt(outfil,
     +       'Le nombre de solutions ne correspond')                    #FR
c    +       'The number of solutions does not correspond')             #GB
           call instxt(outfil,'    ni au nombre de points')             #FR
           call instxt(outfil,'    ni au nombre d''elements')           #FR
c          call instxt(outfil,'    nether to the numbver of points')    #GB
c          call instxt(outfil,'    nor to the number of elements')      #GB
           call afftxt(outfil)
           call dring
           print*,'  nbeobj(ptob)=',nbeobj(ptob)
     +           ,'  nbeobj(ptobj(ptoc))=',nbeobj(ptobj(ptoc)) 
           print*,'  nbsobj(ptob)=',nbsobj(ptob)
     +           ,'  nbsobj(ptobj(ptoc))=',nbsobj(ptobj(ptoc))
           return
         endif
       endif
      elseif(typ3.eq.'msh2'.or.typ3.eq.'msh3'.or.typ3.eq.'emc2'
     +   .or.typ3.eq.'mesh')then
       if(ptoc.le.0)then
         accept_occ=.true.
         return
       endif
        pt=ptocc(fmark)
1       continue
        if(pt.gt.0)then
          ptb=ptobj(pt)
          if(nom3(1:lnom3).eq.namobj(ptb)(1:lnamobj(ptb))
     +    .and.typ.eq.typ3
     +    )then
            call instxt(outfil,
     +                'ERREUR:ACCEPT_OCC: Deux fois l''objet:')         #FR
c    +                'ERREUR:ACCEPT_OCC: Twice the objetc:')           #GB
            call instxt(outfil,typ3//':'//nom3(1:lnom3))
            call afftxt(outfil)
            call dring
            return
          elseif(typ3.ne.typobj(ptb))then
            call instxt(outfil,
     +      'ERREUR:ACCEPT_OCC: Incoherence de type entre:')            #FR
c    +      'ERREUR:ACCEPT_OCC: Incoherence of type between:')          #GB
            call instxt(outfil,
     +      '   '//typ3//' et '//typ//' ==> abandon de l''operation')   #FR
c    +      '   '//typ3//' and '//typ//' ==> we leave the operation')   #GB
            call afftxt(outfil)
            call dring
            print*,'ptob=',ptob,' ptoc=',ptoc
            print*,' typ3="',typ3,'" typ="',typ
     +            ,'" typobj="',typobj(ptb),'"'
            return   
          endif
          pt=nxtocc(pt)
          goto 1
        endif
      elseif(typage(ptob).eq.topologie)then
       if(ptoc.gt.0)then
         accept_occ=.true.
         return
       endif
        pt=ptocc(fmark)
2       continue
        if(pt.gt.0)then
          ptb=ptobj(pt)
          if(nom3(1:lnom3).eq.namobj(ptb)(1:lnamobj(ptb)).and.
     +    (ptsolu(1,pt).le.0.or.ptsolu(2,pt).le.0.or.ptsolu(3,pt).le.0)
     +    )then
            call instxt(outfil,
     +                'ERREUR:ACCEPT_OCC: Deux fois l''objet:')         #FR
c    +                'ERREUR:ACCEPT_OCC: Twice the objetc:')           #GB
            call instxt(outfil,typ3//':'//nom3(1:lnom3))
            call afftxt(outfil)
            call dring
            return
          endif
          pt=nxtocc(pt)
          goto 2
        endif
      endif
      accept_occ=.true.
      end
