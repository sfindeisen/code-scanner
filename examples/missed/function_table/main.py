# The function is called through a container, not by name.
RUN = [exec]

RUN[0]("print('inert')")
