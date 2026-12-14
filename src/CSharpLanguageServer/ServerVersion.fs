module CSharpLanguageServer.ServerVersion

open System.Reflection

/// Release codenames: a Lithuanian place name per release. Add the new version's codename
/// here when releasing (docs/releasing.md).
let private codenames =
    Map.ofList
        [ "0.30.0", "Rusnė"
          "0.29.0", "Merkinė"
          "0.28.0", "Klebiškis"
          "0.27.0", "Vartai"
          "0.26.0", "Dūmiškės"
          "0.25.0", "Punia"
          "0.24.0", "Ignalina"
          "0.23.0", "Skuodas"
          "0.22.0", "Mažeikiai"
          "0.21.0", "Klaipėda"
          "0.20.0", "Kulautuva"
          "0.19.0", "Kapčiamiestis"
          "0.18.0", "Pabradė"
          "0.17.0", "Krokšlys"
          "0.16.0", "Nemunaitis"
          "0.15.0", "Šventoji"
          "0.14.0", "Palanga"
          "0.13.0", "Baltoji Vokė"
          "0.12.0", "Valkininkai"
          "0.11.0", "Jieznas"
          "0.10.0", "Seirijai"
          "0.9.0", "Rūdninkai"
          "0.8.0", "Varėna"
          "0.7.1", "Igliauka"
          "0.7.0", "Simnas"
          "0.6.1", "Marcinkonys"
          "0.6.0", "Alytus"
          "0.5.7", "Marijampolė"
          "0.5.6", "Birštonas"
          "0.5.5", "Prienai"
          "0.5.4", "Šilavotas"
          "0.5.3", "Daugai"
          "0.5.2", "Luksnėnai"
          "0.5.1", "Straigiškė"
          "0.5.0", "Lazdijai"
          "0.4.3", "Meteliai"
          "0.4.2", "Randamonys"
          "0.4.1", "Liškiava"
          "0.4.0", "Druskininkai" ]

/// The server version as shown to users, e.g. "0.29.0 (Merkinė)" or "0.29.0-dev+<commit>".
let versionString () : string =
    let informationalVersion =
        Assembly.GetExecutingAssembly().GetCustomAttribute<AssemblyInformationalVersionAttribute>().InformationalVersion

    let version = informationalVersion.Split('+').[0]

    match codenames |> Map.tryFind version with
    | Some codename -> sprintf "%s (%s)" version codename
    | None -> informationalVersion
