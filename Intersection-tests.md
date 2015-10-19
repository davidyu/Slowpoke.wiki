Notes on intersection tests with applicative pseudocode

####Ray-AABB

```haskell
    ray-AABB ray (AABB xmin xmax ymin ymax zmin zmax) =
        augment $ resolve [ ray-slab ray (Slab xaxis xmin xmax)
                          , ray-slab ray (Slab yaxis ymin ymax)
                          , ray-slab ray (Slab zaxis zmin zmax) ] where
                augment Miss = Miss
                augment Hit (tmin, tmax) = Hit (ray.d * tmin + ray.o, ray.d * tmax + ray.o)

    resolve ts = resolve' (-infinity, infinity) ts where
        resolve' (tmin, tmax) (nextmin, nextmax):ts =
                if tmax' < tmin' then Miss
                                 else resolve' (tmin', tmax') ts
                        where tmin = if tmin > nextmin then tmin else nextmin
                              tmax = if tmax < nextmax then tmax else nextmax
        resolve' (tmin, tmax) [] = Hit (tmin, tmax)

    ray-slab (Ray o d) (Slab axis min max) =
        if d is parallel to axis
        then if min <= axis dot o <= max then (-infinity, +infinity) else (+infinity,-infinity)
        else rearrange ( extractT $ ray-plane (Ray o d) (Plane axis (axis dot min))
                       , extractT $ ray-plane (Ray o d) (Plane axis (axis dot max)) ) where
                rearrange (a, b) = if a < b then (a, b) else (b, a)
```