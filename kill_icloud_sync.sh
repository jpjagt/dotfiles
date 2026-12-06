#!/bin/sh

# Simple script to kill all 'nsurlsessiond' processes

# Function to clean up and exit
cleanup() {
    rm -f ./.nsurlsessiond
    echo "Stopping script."
    exit 0
}

# Trap signals to clean up properly
trap cleanup SIGTERM SIGINT

# Main loop to kill nsurlsessiond processes
while true; do
    pids=$(pgrep -x nsurlsessiond)

    if [ -n "$pids" ]; then
        echo "Killing nsurlsessiond processes: $pids"
        sudo kill $pids
    fi

    # Wait before the next iteration
    sleep 5
done

echo "Done."
