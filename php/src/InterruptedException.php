<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** A call was stopped: its time limit was over, or its progress function returned false. */
class InterruptedException extends BartException
{
}
