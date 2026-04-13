       subroutine sizeof(dimc,stypcle,typcle,nam,lnam,bornes,box,pto)
       character*1 dimc
       character*4 stypcle,typcle
       character*(*) nam
       integer lnam,pto
       integer bornes(3)
       real box(2,3)
      include 'td2d.ins'
      include 'bds.ins'
c ======================================================================
           

c       print*,'SIZEOF: dimc= ',dimc,' stypcle= ',stypcle
c     +       ,' typcle= ',typcle,' nam="',nam(1:lnam),'"'   
      if(pto.le.0)then
        print*,'ERREUR:SIZEOF:Mauvais nom: pas retrouve !"'
     +        ,nam(1:lnam),'"'
        print*,'SIZEOF: dimc= ',dimc,' stypcle= ',stypcle
     +       ,' typcle= ',typcle
        return
      endif
      
      if(typage(pto).eq.topologie)then
c        print*,'    Type: "',typobj(pto),'"  Typage: "topologie"'
c        print*,'    Nombre de sommets: ',nbsobj(pto) 
c        print*,'    d''elements: ',nbeobj(pto)
        bornes(1)=dimobj(pto)
        bornes(2)=nbsobj(pto)
        bornes(3)=nbeobj(pto)
      else
c        print*,'    Nombre de champs de la solution: ',nbcobj(pto) 
        bornes(1)=nbcobj(pto)
        bornes(3)=dimobj(pto)
        if(typage(pto).eq.solu_elm)then
c          print*,'    Nombre de solutions: ',nbeobj(pto) 
          bornes(2)=nbeobj(pto)
        elseif(typage(pto).eq.solu_som)then
c          print*,'    Nombre de solutions: ',nbsobj(pto) 
          bornes(2)=nbsobj(pto)
        endif
      endif
      end
