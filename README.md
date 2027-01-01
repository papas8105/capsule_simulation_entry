Blunt-Body Entry Lab

An interactive R Shiny application for exploring hypersonic atmospheric reentry physics, Thermal Protection System (TPS) trade-offs, and Monte Carlo trajectory/heating dispersion. Built around the Allen & Eggers blunt-body insight: maximizing pressure drag with a detached bow shock reduces convective stagnation heating compared to a sharp nose.
Features

    Explorer Tab

        Interactive controls for nose radius (R), entry velocity (v), altitude (h), and surface emissivity (ε), plus quick presets (Sharp (6 cm) and Capsule (4.69 m)).

        Live metric cards for stagnation heat flux (MW/m²), radiative equilibrium wall temperature (°C / °F), and Billig shock stand-off distance (cm).

        Bow Shock Geometry: Parametric capsule/needle profile with shock stand-off, core heating layer, and deflected streamlines.

        Heat Flux vs. Radius: Sutton–Graves scaling curve highlighting the stagnation-heating reduction from blunting.

        Velocity & Altitude Map: Cached contour grid of stagnation heat flux across altitude and velocity.

    Live Simulation & Info Tab

        Batched Monte Carlo dispersion across Blunt Capsule (R = 4.69 m) and Sharp Nose (R = 6 cm) (varying flight-path angle, ballistic coefficient β, and atmospheric scale height).

        Parallel execution via a per-session PSOCK cluster (parallel::clusterSetRNGStream) with automatic fallback to lapply when multi-core workers are unavailable.

        Play/Pause and Reset controls with P05–P95 heat-flux ribbons and nominal altitude–velocity corridors.

    History & Maths Tab

        Overview of the 1951–1957 NACA Ames work by H. Julian Allen and Alfred J. Eggers Jr.

        Governing equations rendered with MathJax: Sutton–Graves convective heating, radiative equilibrium temperature, and Billig shock stand-off correlation.
# capsule_simulation_entry
