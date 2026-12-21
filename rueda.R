# Mapa radial propio. Las posiciones se calculan una vez para que al filtrar
# cada institución conserve su lugar. La ciudadanía ocupa el centro.
paleta <- c("Autonomía funcional"="#704498", Departamental="#99600C",
            "Ejecutivo y vinculados"="#006D70", Justicia="#BE473A",
            Legislativo="#315EB0", Ciudadanía="#162F49")
ang <- seq_len(nrow(nodos)-1) * 360 / (nrow(nodos)-1) - 90
nodos$angulo <- 0
nodos$angulo[nodos$id != "centro"] <- ang
radio <- ifelse(nodos$id == "centro", 0, 265)
nodos$x <- round(radio * cos(nodos$angulo*pi/180))
nodos$y <- round(radio * sin(nodos$angulo*pi/180))
rownames(nodos) <- nodos$id

rueda <- function(d, foco) {
  visibles <- unique(c(d$origen, d$destino, foco))
  # Un mismo par puede tener varias relaciones. El detalle conserva cada una.
  pares <- unique(d[c("origen","destino")])
  lineas <- lapply(seq_len(nrow(pares)), function(i) {
    a <- nodos[pares$origen[i], ]
    b <- nodos[pares$destino[i], ]
    camino <- sprintf("M %d %d Q %d %d %d %d", a$x,a$y,
                      round((a$x+b$x)*.25),round((a$y+b$y)*.25),b$x,b$y)
    htmltools::tag("path",list(d=camino,fill="none",stroke="#148882",
        opacity=if(nrow(pares)>35) .19 else .77, "stroke-width"=2))
  })
  puntos <- lapply(seq_len(nrow(nodos)), function(i) {
    n <- nodos[i, ]
    centro <- n$id == "centro"
    izq <- n$x < 0
    color <- paleta[[n$sector]]
    activo <- n$id == foco
    giro <- n$angulo + if(izq) 180 else 0
    htmltools::tag("g",list(transform=sprintf("translate(%d %d) rotate(%g)",n$x,n$y,giro),
      class=paste("nodo",paste0("sector",match(n$sector,names(paleta)))),role="button",tabindex="0","data-id"=n$id,"aria-label"=n$nombre,
      opacity=if(n$id %in% visibles) 1 else .68,
      htmltools::tag("circle",list(r=if(centro) 49 else if(activo) 10 else 6,
        fill=color,stroke=if(activo) "#EDB240" else "white","stroke-width"=if(activo) 4 else 1)),
      htmltools::tag("text",list(x=if(centro) 0 else if(izq) -15 else 15,y=5,
        "text-anchor"=if(centro) "middle" else if(izq) "end" else "start",
        "font-size"=if(nchar(n$nombre)>20) 12 else 15,
        "font-weight"=if(activo) 800 else 600,fill=if(centro) "white" else color,n$nombre))))
  })
  tags$svg(viewBox="-445 -445 890 890",width="100%",role="group",
           "aria-label"="Elegí un nodo para ver sus vínculos",lineas,puntos)
}
