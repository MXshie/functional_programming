package fp

enum PlayerEvent:
  case Victory(opponentMMR: Int)
  case Defeat //поражения
  case RageQuit //штрафы
  case SeasonalCalibration(coefficient: Double)