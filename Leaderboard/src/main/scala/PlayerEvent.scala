package fp

enum PlayerEvent:
  case Win(delta: WinDelta)
  case Loss(delta: LossDelta)
  case RageQuit(penalty: RagePenalty)
  case SeasonReset(factor: ResetFactor)