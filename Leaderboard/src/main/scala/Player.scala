package fp

final case class Player(
                         id: String,
                         nickname: String,
                         initialMMR: Int,
                         events: List[PlayerEvent]
                       )