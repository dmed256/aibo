"""
Keep pinned chats in pin order, independent of activity.
"""

import sqlalchemy as sa
from alembic import op

revision = "0007_chat_pins"
down_revision = "0006_error_messages"
branch_labels = None
depends_on = None


def upgrade() -> None:
    op.add_column(
        "chats", sa.Column("pinned_at", sa.DateTime(timezone=True), nullable=True)
    )


def downgrade() -> None:
    op.drop_column("chats", "pinned_at")
