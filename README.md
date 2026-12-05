# Repartix

## Para levantar todo ya setupeado

```
docker-compose up -d
ghcid -c='stack repl' --run=':main' --warning
cd ui
pnpm start
```

## Instalación

Todo el entorno (GHC, stack, HLS, fourmolu, librerías nativas, pnpm, pgroll)
lo provee nix. Con [nix](https://nixos.org/download) y
[direnv](https://direnv.net/) instalados:

```
direnv allow
```

(o, sin direnv, `nix develop` para entrar al shell).

**No instalar GHC con ghcup ni dejar que stack lo instale**: stack está
configurado con `system-ghc: true` / `install-ghc: false` y usa el GHC del
shell de nix, que es el mismo con el que están compilados HLS y fourmolu.

### Dependencias Haskell

- `stack.yaml` + `stack.yaml.lock` son la única fuente de verdad de las
  versiones. `nix build` las lee de ahí con
  [stacklock2nix](https://github.com/cdepillabout/stacklock2nix).
- `package.yaml` define el paquete; `repartix.cabal` se genera con `hpack`
  (stack lo regenera solo) y se commitea, porque `nix build` lo necesita.
- Si se cambia el snapshot de `stack.yaml`, tiene que usar el mismo GHC que
  `ghcVersion` en `flake.nix`.

### Buildear el Backend

```
stack build
```

### Correr las migraciones

Para correr las migraciones corremos el comando:

```
stack run repartix -- migrations init
stack run repartix -- migrations migrate ./migrations
```

### Correr la base de datos

```
docker-compose up
```

### Correr el Backend

Con hotreload:

```
ghcid -c='stack repl' --run=':main' --warning
```

Sin hotreload:

```
stack run
```

### Correr el Frontend

Entramos a la carpeta de ui y corremos 

 ```
pnpm install 
pnpm start
 ```


## Licencia

Copyright (C) 2024-2026 Lucas David Traverso

Este programa es software libre: podés redistribuirlo y/o modificarlo bajo los
términos de la [GNU Affero General Public License](LICENSE), versión 3
únicamente (`AGPL-3.0-only`), tal como la publica la Free Software Foundation.

En particular, si ofrecés una versión modificada de repartix como servicio a
través de una red, tenés que poner a disposición de sus usuarios el código
fuente completo de esa versión, bajo la misma licencia.

Este programa se distribuye con la esperanza de que sea útil, pero SIN NINGUNA
GARANTÍA; ni siquiera la garantía implícita de COMERCIABILIDAD o APTITUD PARA
UN PROPÓSITO PARTICULAR. Ver el texto completo de la licencia en
[LICENSE](LICENSE).
