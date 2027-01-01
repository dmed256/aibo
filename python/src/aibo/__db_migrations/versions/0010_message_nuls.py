"""Repair NUL-containing message JSON that PostgreSQL cannot query."""

import json

import sqlalchemy as sa
from alembic import op

from aibo.common.text import visible_nuls

revision = "0010_message_nuls"
down_revision = "0009_manual_goals"
branch_labels = None
depends_on = None


def upgrade() -> None:
    connection = op.get_bind()
    # Read raw JSON text: extracting JSON fields can fail before we reach them.
    rows = connection.execute(
        sa.text(
            "SELECT id, data::text FROM chat_messages "
            "WHERE strpos(data::text, :escape) > 0"
        ),
        {"escape": r"\u0000"},
    )
    for message_id, raw in rows:
        original = json.loads(raw)
        repaired = visible_nuls(original)
        if repaired != original:
            connection.execute(
                sa.text(
                    "UPDATE chat_messages SET data = CAST(:data AS json) WHERE id = :id"
                ),
                {"id": message_id, "data": json.dumps(repaired)},
            )


def downgrade() -> None:
    # Restoring invalid characters would make repaired transcripts unreadable.
    pass
