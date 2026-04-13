      subroutine copy_iso(fmark1,fmark2)
      integer fmark1,fmark2
c      copie fmark1 sur fmark2
      include 'td2d.ins'
      include 'td2d_ecran.ftn_ins'
c ======================================================================
      integer i,k

      drwiso(fmark2)=drwiso(fmark1)
      nbiso(fmark2)=nbiso(fmark1)
      vmiso(fmark2)=vmiso(fmark1)
      vmaso(fmark2)=vmaso(fmark1)
      nbbase(fmark2)=nbbase(fmark1)
      do i=1,nbbase(fmark1)
        do k=1,3
          colbas(k,i,fmark2)=colbas(k,i,fmark1)
        enddo
      enddo
      do i=1,nbvals(fmark1)
        do k=1,2
          ncobas(k,i,fmark2)=ncobas(k,i,fmark1)
        enddo
        valbas(i,fmark2)=valbas(i,fmark1)
        denbas(i,fmark2)=denbas(i,fmark1)
        raibas(i,fmark2)=raibas(i,fmark1)
      enddo
      nbvals(fmark2)=nbvals(fmark1)
      filiso(fmark2)=filiso(fmark1)
      sviso(fmark2)=sviso(fmark1)
      end
