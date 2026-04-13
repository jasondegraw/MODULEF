      integer function creer_obj(nom,typ,typag,dimm)
      character*(*) nom
      character*4 typ
      integer typag,dimm
c     creer un objet de nom nom 
       include 'td2d.ins'
      external find_obj,get_obj
      integer  find_obj,get_obj
c ======================================================================
      integer i,lbuf,count
      character*256 buf

c     demande une place de libre dans l'ensemble des objets 
      creer_obj=get_obj()
      if(creer_obj.le.0)then
        call instxt(outfil,
     +  'CREER_OBJ:ERREUR:Trop de noms crees. Abandon')                 #FR
c    +  'CREER_OBJ:ERROR:Too many names. We leave')                     #GB
        call afftxt(outfil)
        call dring
        return  ! si plus de place 
      endif
      lbuf=len(nom)
      buf=nom(1:lbuf)
c     on verifie que le nom n'existe pas deja 
      i=find_obj(buf(1:lbuf),typ,typag,dimm)
      if(i.ne.0)then
        count=-1
1       continue
        if(count.le.99)then   
          count=count+1
          write(buf(lbuf+1:lbuf+2),'(i2.2)')count
c         on verifie que le nom n'existe pas deja 
          i=find_obj(buf(1:lbuf+2),typ,typag,dimm)
          if(i.ne.0)then
            goto 1
          endif
          lbuf=lbuf+2
        else
          call instxt(outfil,
     +        'CREER_OBJ:ERREUR:Trop de noms crees. Abandon')           #FR
c    +        'CREER_OBJ:ERREUR :All names are used')                   #GB
          call afftxt(outfil)
          call dring
          lnamobj(creer_obj)=0  ! libere l'objet 
          creer_obj=0
          return
        endif
      endif
      lnamobj(creer_obj)=lbuf
      namobj(creer_obj)=buf(1:lbuf)
      typobj(creer_obj)=typ
      typage(creer_obj)=typag
      dimobj(creer_obj)=dimm
      end
