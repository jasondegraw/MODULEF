      integer function get_obj()
c     renvoie l'adresse d'un objet de libre
       include 'td2d.ins'
c ======================================================================
      integer i

      do i=1,nbobj
        if(lnamobj(i).le.0)then
          get_obj=i
          goto 1
        endif
      enddo
      if(nbobj.lt.maxobj)then
        nbobj=nbobj+1
        get_obj=nbobj
      else
        call instxt(outfil,'GET_OBJ: IL N''A PLUS D''OBJETS DE LIBRE..')#FR
c       call instxt(outfil,'GET_OBJ: NO MORE OBJECTS FREE..')           #GB
        call afftxt(outfil)
        get_obj=0
      endif
1     continue
      if(get_obj.gt.0)then
c       initialisation
        do i=1,3
          extrem(1,i,get_obj)=infini
          extrem(2,i,get_obj)=-infini
        enddo
        lnamobj(get_obj)=0
        dimobj(get_obj)=0
        typage(get_obj)=topologie
        typobj(get_obj)='xxxx'
        nbeobj(get_obj)=0
        nbsobj(get_obj)=0
        nbcobj(get_obj)=0
        adtyp(get_obj) =0
        adsom(get_obj) =0
        advoi(get_obj) =0
        adflg(get_obj) =0
        adorig(get_obj)=0
        adnume(get_obj)=0
        adrefe(get_obj)=0
        adreff(get_obj)=0
        adcoor(get_obj)=0
        adrefs(get_obj)=0
        adnum(get_obj) =0
        adsol(get_obj) =0
c       initialisation pour fonctions ( pas de fonctions )
        leqobj(1,get_obj)=1
        equobj(1,get_obj)='?'
        leqobj(2,get_obj)=1
        equobj(2,get_obj)='?'
        leqobj(3,get_obj)=1
        equobj(3,get_obj)='?'
        namobj(get_obj)='bidon'
        do i=1,2
          mipobj(i,get_obj)=0.
          mapobj(i,get_obj)=2.*pi
          stpobj(i,get_obj)=pi/20.
        enddo
        chfobj(get_obj)=courbe_fonc
        tyfobj(get_obj)=cartesienne_fonc
      endif
      end
